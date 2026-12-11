{- | What a snapshot holds: the change list and the help-test settings,
gathered from the local repository and the forge, then decided purely.

Gathering, per ref play merged (the tooling branch left out): what the
line is (an upstream branch, an upstream pull request ref, a hardened
pull request @<owner>/harden-<N>@, our branch, another ref), the pull
request it is about (by its number; for our branch, the forge's listing
by head branch, else the pull request whose head is the commit merged),
the upstream pull requests it carries, and the counts and subjects the
list shows. Then 'planChanges' decides, as release-notes.py did: each
pull request once, at the line about it or else the first line carrying
it; a pull request the base or an upstream branch holds whole is never
listed; a hardened branch carries nothing but its pull request.
-}
module LarpTools.Publish.Changes
    ( -- * Gathering
      ChangesInput (..)
    , gatherFacts
    , gatherMerges

      -- * Refs
    , RefKind (..)
    , classifyRef
    , ownBranch

      -- * Lines and the decision
    , Line (..)
    , Detail (..)
    , PullInfo (..)
    , HardenCounts (..)
    , Candidate (..)
    , carriedOf
    , planChanges
    , titlesNeeded

      -- * Help-test settings
    , SwitchLine (..)
    , parseSwitches
    , applicableSwitches

      -- * Errors
    , ChangesError (..)
    , describeChangesError
    ) where

import Control.Monad (foldM, forM, forM_, unless, when)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Char (isDigit, isUpper)
import Data.List (partition, sort)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time (Day)
import Effectful (Eff, (:>))
import Numeric.Natural (Natural)
import Text.Read (readMaybe)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import LarpTools.Forge.Effect.Pulls (Pulls, getPull, listPulls)
import LarpTools.Forge.Error (ApiFailure, describeApiFailure)
import LarpTools.Forge.Pull (BranchHead (..), Head (..), PrState (..), PullFilter (..), PullQuery (..), PullRequest (..))
import LarpTools.Forge.Types (BranchName (..), ForgeNumber (..), Login (..), Sha, Tag, UserAgent, renderRepoRef, renderSha)
import LarpTools.Git (GitFailure, describeGitFailure)
import LarpTools.Publish.Facts (Adds (..), Change (..), Extra (..), Facts (..), Switch (..), SwitchKind (..), changeNumber)
import LarpTools.Publish.Markup (RepoSide (..), Site (..))
import LarpTools.Publish.Numbers (ImportedNumber (..), toForge)
import LarpTools.Publish.PlayList (ListLine (..), Merge (..), PlayList (..), matchList, playMerges)
import LarpTools.Release.Spec (CacheRule (..), cacheLabel)
import LarpTools.Repo
    ( CommitInfo (..)
    , MergeFilter (..)
    , RefFilter (..)
    , Repo
    , Walk (..)
    , changedPaths
    , commitInfo
    , firstParents
    , grepWord
    , mergeBase
    , reflog
    , refsUnder
    , remoteRefs
    , resolveCommit
    , revList
    , walkFrom
    )


-- | What gathering needs.
data ChangesInput = ChangesInput
    { site :: Site
    , owner :: Text
    -- ^ The owner part of our branch names (@<owner>/harden-<N>@), and
    -- the login of our pull requests upstream.
    , agent :: UserAgent
    -- ^ For the one git request to the forge (the pull request heads).
    , release :: Tag
    , baseCommit :: Sha
    , commit :: Sha
    -- ^ The played commit.
    , snapshot :: BranchName
    , list :: PlayList
    , switchesName :: Text
    -- ^ The switches file, as messages name it.
    , switchesText :: Text
    , cacheRules :: [CacheRule]
    }


-- | The local refs of upstream's pull requests (@upstream-pr/N@).
prRefs :: Text
prRefs = "refs/remotes/upstream-pr/"


-- | What a ref the list names is.
data RefKind
    = -- | @upstream/<name>@: an upstream branch.
      UpstreamRef Text
    | -- | @upstream-pr/<N>@.
      UpstreamPrRef ImportedNumber
    | -- | @<owner>/harden-<N>@ (or a remote's copy of it).
      HardenRef ImportedNumber
    | -- | Another branch of ours.
      OwnRef Text
    | -- | The release tooling's own branch (@<owner>/fork-release-ci@):
      -- not a change.
      ToolingRef
    | -- | Anything else.
      OtherRef
    deriving stock (Eq, Show)


-- | A ref as our branch's name: a remote's copy (@<remote>/<owner>/...@)
-- without the remote.
ownBranch :: Text -> Text -> Text
ownBranch owner ref = case T.breakOn "/" ref of
    (remote, rest)
        | not (T.null remote)
        , Just after <- T.stripPrefix "/" rest
        , (owner <> "/") `T.isPrefixOf` after ->
            after
    _ -> ref


-- | What a ref is.
classifyRef :: Text -> Text -> RefKind
classifyRef owner ref
    | Just name <- T.stripPrefix "upstream/" ref = UpstreamRef name
    | Just n <- T.stripPrefix "upstream-pr/" ref, Just number <- digits n = UpstreamPrRef number
    | branch == owner <> "/fork-release-ci" = ToolingRef
    | Just n <- T.stripPrefix (owner <> "/harden-") branch, Just number <- digits n = HardenRef number
    | (owner <> "/") `T.isPrefixOf` branch = OwnRef branch
    | otherwise = OtherRef
  where
    branch = ownBranch owner ref
    digits t
        | not (T.null t) && T.all isDigit t = ImportedNumber <$> readMaybe (T.unpack t)
        | otherwise = Nothing


-- | An upstream pull request as the list needs it.
data PullInfo = PullInfo
    { number :: ForgeNumber
    , title :: Text
    , headSha :: Maybe Sha
    }
    deriving stock (Eq, Show)


-- | A hardened branch's counts: its own commits (merges left out) past
-- the pull request's head and what play held before it; the branch's
-- last merge (or the head, if none); the commits after that merge.
data HardenCounts = HardenCounts
    { own :: Natural
    , lastMerge :: Sha
    , sinceLastMerge :: Natural
    }
    deriving stock (Eq, Show)


-- | One ref play merged, as gathered.
data Line = Line
    { ref :: Text
    , merged :: Sha
    , subject :: Text
    -- ^ The merged commit's subject.
    , addsToBase :: Natural
    -- ^ The commits it adds to the base release.
    , detail :: Detail
    }
    deriving stock (Eq, Show)


-- | What a line is about and carries.
data Detail
    = UpstreamLine Text Day
    | -- | @upstream-pr/N@: that pull request, nothing carried.
      PrLine PullInfo
    | -- | @<owner>/harden-<N>@: the pull request, what the branch carries,
      -- the counts.
      HardenLine Text PullInfo (Map ForgeNumber Sha) HardenCounts
    | -- | Another branch: the pull request it is about (if any), what it
      -- carries (each pull request and where it leaves its ref), and its
      -- own commits' subjects (oldest first).
      BranchLine (Maybe PullInfo) (Map ForgeNumber Sha) [Text]
    deriving stock (Eq, Show)


-- | A pull request ref a branch's own commits are in: where the branch
-- leaves the ref (the merge base of the two), and every head the ref
-- had (its tip and what its reflog recorded).
data Candidate = Candidate
    { number :: ImportedNumber
    , leaves :: Sha
    , heads :: Set Sha
    }
    deriving stock (Eq, Show)


-- | The pull requests a branch carries, and where it leaves each ref: it
-- leaves the ref at a head the ref had (the pull request moved on since),
-- or at a commit that is no other candidate's head (the pull request took
-- in the branch's commits). A pull request built on another's commits is
-- not carried by holding only those: the branch leaves it at the other's
-- head.
carriedOf :: [Candidate] -> Map ImportedNumber Sha
carriedOf candidates =
    Map.fromList
        [ (c.number, c.leaves)
        | c <- candidates
        , Set.member c.leaves c.heads || not (any (\o -> o.number /= c.number && Set.member c.leaves o.heads) candidates)
        ]


-- | Why the facts could not be gathered.
data ChangesError
    = ChangesGit Text GitFailure
    | ChangesForge Text ApiFailure
    | -- | The list does not describe play's merges.
      ListMismatch Text
    | -- | Two lines are about the same pull request: its number, the
      -- second line.
      TwiceAbout ForgeNumber Text
    | -- | A hardened branch carries other pull requests.
      HardenCarries Text ForgeNumber [ForgeNumber]
    | -- | A hardened branch has commits before its last merge.
      HardenShape Text
    | -- | A hardened branch without its pull request's local ref.
      NoPrRef Text ImportedNumber
    | -- | A line adds nothing past what play held before it.
      AddsNothing Text
    | -- | A pull request the host numbers so mirrors another number.
      Mirrors ForgeNumber Text
    | -- | A pull request a line is about is not in the titles gathered.
      NoTitle ForgeNumber
    | -- | The switches file: its name, the line number, why.
      SwitchesLine Text Int Text
    deriving stock (Eq, Show)


-- | One line for a person.
describeChangesError :: ChangesError -> Text
describeChangesError = \case
    ChangesGit what failure -> what <> ": " <> describeGitFailure failure
    ChangesForge what failure -> what <> ": " <> describeApiFailure failure
    ListMismatch why -> why
    TwiceAbout n ref -> "two lines are about #" <> num n <> "; the second is " <> ref
    HardenCarries ref own others ->
        ref
            <> " carries "
            <> T.intercalate ", " ["#" <> num n | n <- others]
            <> " besides #"
            <> num own
            <> ": a hardened branch is the base merged with the PR's head, then its own commits"
    HardenShape branch ->
        branch <> " has commits of its own before its last merge: rebuild it as the base merged with the PR's head, then its commits"
    NoPrRef branch n -> "no local upstream-pr/" <> T.pack (show n.unImportedNumber) <> " ref for " <> branch <> ": fetch the PR first"
    AddsNothing ref -> ref <> " adds no commit to what play merged before it: drop its line"
    Mirrors n label ->
        "upstream PR #" <> num n <> " on the forge mirrors another (head " <> label <> "): check the host's number-shift"
    NoTitle n -> "no title gathered for #" <> num n
    SwitchesLine name line why -> name <> " line " <> T.pack (show line) <> ": " <> why
  where
    num n = T.pack $ show n.unForgeNumber


-- | Play's merges, checked against the list (each ref in order, each pin
-- at the commit merged).
gatherMerges :: (Repo :> es) => Sha -> Sha -> PlayList -> Eff es (Either ChangesError [Merge])
gatherMerges base commit list = runExceptT $ do
    log' <- git "the first-parent log" $ firstParents base commit
    merges <- except $ either (Left . ListMismatch) Right $ playMerges commit log'
    pins <- forM list.lines $ \line -> case line.pin of
        Nothing -> pure Nothing
        Just pin -> git ("the pin " <> pin) $ resolveCommit pin
    except $ either (Left . ListMismatch) Right $ matchList commit list merges pins
    pure merges


-- | Gather a snapshot's facts.
gatherFacts :: (Repo :> es, Pulls :> es) => ChangesInput -> Eff es (Either ChangesError Facts)
gatherFacts input = runExceptT $ do
    merges <- ExceptT $ gatherMerges input.baseCommit input.commit input.list
    let kinds = [(m, classifyRef input.owner m.ref) | m <- merges]
        befores = scanl (\acc m -> acc <> [m.merged]) [input.baseCommit] (map fst kinds)
        counted = [(m, kind, before) | ((m, kind), before) <- zip kinds befores, kind /= ToolingRef]
    knownBase <- prsMergedInto input.baseCommit
    knownUpstream <- fmap concat $ forM [m | (m, UpstreamRef _, _) <- counted] $ \m -> prsMergedInto m.merged
    let known = Set.fromList $ map (toForge input.site.shift) $ knownBase <> knownUpstream
    (lines', cache) <- foldM (gatherLine input) ([], Map.empty) counted
    let lines'' = reverse lines'
    needed <- except $ titlesNeeded known lines''
    titles <- foldM (fetchTitle input) cache needed
    changes <- except $ planChanges known lines'' titles
    let carriedSet = Set.fromList $ mapMaybe changeNumber changes
    parsed <- except $ parseSwitches input.switchesName input.switchesText
    let applying = applicableSwitches input.site carriedSet parsed
    forM_ applying $ \(line, s) -> do
        found <- git ("git grep " <> s.variable) $ grepWord input.commit s.variable
        unless found $
            throwE $
                SwitchesLine input.switchesName line $
                    s.variable <> " is not in " <> T.take 12 (renderSha input.commit) <> ", which carries #" <> T.pack (show s.number.unForgeNumber)
    paths <- git "the changed paths" $ changedPaths input.baseCommit input.commit (map (.path) input.cacheRules)
    pure
        Facts
            { release = input.release
            , baseCommit = input.baseCommit
            , commit = input.commit
            , snapshot = input.snapshot
            , cache = cacheLabel input.cacheRules paths
            , changes
            , switches = orderSwitches $ map snd applying
            }
  where
    orderSwitches ss = let (undo, tries) = partition isUndo ss in undo <> tries
    isUndo s = case s.kind of
        Undo _ -> True
        Try _ _ -> False
    prsMergedInto c = do
        refs <- git "the pull request refs" $ refsUnder (MergedInto c) prRefs
        pure $ mapMaybe (prNumber . fst) refs


-- | One line's facts, with the pull requests read so far.
gatherLine
    :: (Repo :> es, Pulls :> es)
    => ChangesInput
    -> ([Line], Map ForgeNumber PullInfo)
    -> (Merge, RefKind, [Sha])
    -> ExceptT ChangesError (Eff es) ([Line], Map ForgeNumber PullInfo)
gatherLine input (done, cache) (m, kind, before) = do
    info <- git ("the commit " <> renderSha m.merged) $ commitInfo m.merged
    adds <- count $ walkFrom [renderSha m.merged] `hiding` [renderSha input.baseCommit]
    let line detail = Line {ref = m.ref, merged = m.merged, subject = info.subject, addsToBase = adds, detail}
    case kind of
        UpstreamRef name -> pure (line (UpstreamLine name info.date) : done, cache)
        UpstreamPrRef n -> do
            (pull, cache') <- fetchPull input cache (toForge input.site.shift n)
            pure (line (PrLine pull) : done, cache')
        HardenRef n -> do
            let branch = ownBranch input.owner m.ref
                prRef = prRefs <> T.pack (show n.unImportedNumber)
            exists <- git "the pull request ref" $ refsUnder AllRefs prRef
            when (null exists) $ throwE $ NoPrRef branch n
            (pull, cache') <- fetchPull input cache (toForge input.site.shift n)
            carried <- carriedBy m
            head' <- git "the pull request's head" $ mergeBase prRef (renderSha m.merged)
            let hidden = renderSha head' : map renderSha before
            own <- count (walkFrom [renderSha m.merged]) {hidden, merges = NoMerges}
            lastMerges <- git "the branch's merges" $ revList (walkFrom [renderSha m.merged]) {hidden, merges = OnlyMerges}
            let last' = fromMaybe head' $ listToMaybe lastMerges
            since <- count (walkFrom [renderSha m.merged]) {hidden = [renderSha last'], merges = NoMerges}
            pure (line (HardenLine branch pull carried HardenCounts {own, lastMerge = last', sinceLastMerge = since}) : done, cache')
        _ -> do
            (own, cache') <- case kind of
                OwnRef branch -> ownPull input cache branch m.merged
                _ -> pure (Nothing, cache)
            carried <- carriedBy m
            subjects <- ownSubjects m before
            pure (line (BranchLine own carried subjects) : done, cache')
  where
    count walk = fromIntegral . length <$> git "rev-list" (revList walk)
    hiding walk hidden = walk {hidden}
    carriedBy merge' = do
        own <- git "the branch's own commits" $ revList (walkFrom [renderSha merge'.merged]) {hidden = [renderSha input.baseCommit], hiddenRemotes = ["upstream/*"]}
        if null own
            then pure Map.empty
            else do
                refs <- git "the pull request refs" $ refsUnder (Containing own) prRefs
                candidates <- forM [(n, tip) | (name, tip) <- refs, Just n <- [prNumber name]] $ \(n, tip) -> do
                    leaves <- git "a merge base" $ mergeBase (renderSha tip) (renderSha merge'.merged)
                    recorded <- git "a pull request ref's reflog" $ reflog (prRefs <> T.pack (show n.unImportedNumber))
                    pure Candidate {number = n, leaves, heads = Set.fromList (tip : recorded)}
                pure $ Map.mapKeys (toForge input.site.shift) $ carriedOf candidates
    ownSubjects merge' prior = do
        commits <- git "the line's own commits" $ revList (walkFrom [renderSha merge'.merged]) {hidden = map renderSha prior, merges = NoMerges}
        forM (reverse commits) $ \c -> (.subject) <$> git ("the commit " <> renderSha c) (commitInfo c)


-- | The pull request our branch is about: ours from the forge's listing
-- by head branch (the open one, else the first), else the one whose head
-- is the commit merged.
ownPull
    :: (Repo :> es, Pulls :> es)
    => ChangesInput
    -> Map ForgeNumber PullInfo
    -> Text
    -> Sha
    -> ExceptT ChangesError (Eff es) (Maybe PullInfo, Map ForgeNumber PullInfo)
ownPull input cache branch merged = do
    found <- fromForge ("the pull requests from " <> branch) $ listPulls input.site.upstream PullQuery {state = AnyState, poster = Nothing, headBranch = Just (BranchName branch)}
    let ours = [p | p <- found, p.author == Login input.owner]
    case filter ((== Open) . (.state)) ours <> ours of
        p : _ -> pure (Just $ pullInfo p, cache)
        [] -> do
            heads <- git "upstream's pull request heads" $ remoteRefs (input.site.web <> "/" <> renderRepoRef input.site.upstream <> ".git") input.agent "refs/pull/*/head"
            let numbers = sort [ForgeNumber n | (sha, name) <- heads, sha == merged, Just n <- [pullHeadNumber name]]
            (pulls, cache') <- foldM (\(acc, c) n -> (\(p, c') -> (acc <> [(n, p)], c')) <$> fetchPullRaw input c n) ([], cache) numbers
            pure $ case [p | (_, (p, True)) <- pulls] <> [p | (_, (p, _)) <- pulls] of
                p : _ -> (Just p, cache')
                [] -> (Nothing, cache')
  where
    pullHeadNumber name = do
        rest <- T.stripPrefix "refs/pull/" name
        n <- T.stripSuffix "/head" rest
        if not (T.null n) && T.all isDigit n then readMaybe (T.unpack n) else Nothing


-- | A pull request, read once a run.
fetchPull :: (Pulls :> es) => ChangesInput -> Map ForgeNumber PullInfo -> ForgeNumber -> ExceptT ChangesError (Eff es) (PullInfo, Map ForgeNumber PullInfo)
fetchPull input cache n = do
    ((p, _), cache') <- fetchPullRaw input cache n
    pure (p, cache')


-- | A pull request and whether it is open, read once a run (the cache
-- keeps the open ones' state only through the first read).
fetchPullRaw
    :: (Pulls :> es)
    => ChangesInput
    -> Map ForgeNumber PullInfo
    -> ForgeNumber
    -> ExceptT ChangesError (Eff es) ((PullInfo, Bool), Map ForgeNumber PullInfo)
fetchPullRaw input cache n = do
    p <- fromForge ("upstream PR #" <> T.pack (show n.unForgeNumber)) $ getPull input.site.upstream n
    case mirrored p.headLabel of
        Just g | toForge input.site.shift (ImportedNumber g) /= n -> throwE $ Mirrors n p.headLabel
        _ -> pure ()
    let info = pullInfo p
    pure ((info, p.state == Open), Map.insert n info cache)
  where
    -- A mirror's head label ends in /gh-<N>: the number on GitHub.
    mirrored label = case T.breakOnEnd "/gh-" label of
        ("", _) -> Nothing
        (_, digits) | not (T.null digits) && T.all isDigit digits -> readMaybe (T.unpack digits)
        _ -> Nothing


-- | A title for each pull request the list needs and has not read.
fetchTitle :: (Pulls :> es) => ChangesInput -> Map ForgeNumber PullInfo -> ForgeNumber -> ExceptT ChangesError (Eff es) (Map ForgeNumber PullInfo)
fetchTitle input cache n
    | Map.member n cache = pure cache
    | otherwise = snd <$> fetchPull input cache n


pullInfo :: PullRequest -> PullInfo
pullInfo p = PullInfo {number = p.number, title = p.title, headSha = headOf p.head}
  where
    headOf = \case
        FromBranch b -> Just b.sha
        FrozenImport sha -> Just sha
        HeadRepoGone _ sha -> Just sha


-- | @refs/remotes/upstream-pr/N@'s number.
prNumber :: Text -> Maybe ImportedNumber
prNumber name = do
    n <- T.stripPrefix prRefs name
    if not (T.null n) && T.all isDigit n then ImportedNumber <$> readMaybe (T.unpack n) else Nothing


-- | Each line, with the pull requests it carries (not held whole by the
-- base or an upstream branch, not the one it is about) and, of those,
-- the ones the list shows there (not listed before, not another line's),
-- in order.
data Planned = Planned Line (Map ForgeNumber Sha) [ForgeNumber]


plan :: Set ForgeNumber -> [Line] -> Either ChangesError [Planned]
plan known lines' = do
    claimed <- foldM claim Set.empty lines'
    mapM_ hardenAlone lines'
    pure $ snd $ foldl (step claimed) (Set.empty, []) lines'
  where
    about line = case line.detail of
        PrLine p -> Just p.number
        HardenLine _ p _ _ -> Just p.number
        BranchLine own _ _ -> (.number) <$> own
        UpstreamLine _ _ -> Nothing
    carried line = Map.filterWithKey (\n _ -> Just n /= about line && not (Set.member n known)) $ case line.detail of
        HardenLine _ _ c _ -> c
        BranchLine _ c _ -> c
        _ -> Map.empty
    claim acc line = case about line of
        Just n
            | Set.member n acc -> Left $ TwiceAbout n line.ref
            | otherwise -> Right $ Set.insert n acc
        Nothing -> Right acc
    hardenAlone line = case line.detail of
        HardenLine _ p _ _
            | not (Map.null (carried line)) -> Left $ HardenCarries line.ref p.number (Map.keys $ carried line)
        _ -> Right ()
    step claimed (listed, done) line =
        let others = maybe claimed (`Set.delete` claimed) (about line)
            new = [n | n <- Map.keys (carried line), not (Set.member n listed), not (Set.member n others)]
            shown = Set.fromList new <> maybe Set.empty Set.singleton (about line)
         in (listed <> shown, done <> [Planned line (carried line) new])


-- | The pull requests whose titles the list needs: the ones lines carry
-- and show (the ones lines are about are read with them).
titlesNeeded :: Set ForgeNumber -> [Line] -> Either ChangesError [ForgeNumber]
titlesNeeded known lines' = concatMap (\(Planned _ _ new) -> new) <$> plan known lines'


-- | The change list, given the pull requests' titles.
planChanges :: Set ForgeNumber -> [Line] -> Map ForgeNumber PullInfo -> Either ChangesError [Change]
planChanges known lines' titles = concat <$> (plan known lines' >>= mapM items)
  where
    items (Planned line carried new) = do
        carriedItems <- mapM (fmap (pullChange Nothing) . titled) new
        case line.detail of
            UpstreamLine name date -> Right [UpstreamAt {name, at = line.merged, date, count = line.addsToBase}]
            PrLine p -> Right $ stacked line $ carriedItems <> [pullChange Nothing p]
            HardenLine branch p _ counts -> do
                extra <-
                    if counts.own == 0
                        then Right Nothing
                        else
                            if counts.sinceLastMerge /= counts.own
                                then Left $ HardenShape branch
                                else Right $ Just $ Hardening counts.own counts.lastMerge line.merged
                Right $ stacked line $ carriedItems <> [pullChange extra p]
            BranchLine (Just p) _ _ ->
                let plus = if p.headSha /= Just line.merged && isJust p.headSha then Just (Plus line.subject) else Nothing
                 in Right $ stacked line $ carriedItems <> [pullChange plus p]
            BranchLine Nothing _ subjects
                | null carriedItems -> case nonEmpty subjects of
                    Just ne -> Right [ExtraChange ne]
                    Nothing -> Left $ AddsNothing line.ref
                | line.merged `notElem` Map.elems carried -> Right $ stacked line $ plusLast line carriedItems
                | otherwise -> Right $ stacked line carriedItems
    titled n = maybe (Left $ NoTitle n) Right $ Map.lookup n titles
    pullChange extra p = PullChange {number = p.number, title = p.title, extra, adds = Nothing}
    plusLast line = \case
        [] -> []
        xs -> init xs <> [setExtra (Plus line.subject) (last xs)]
    stacked line xs
        | null xs || (line.addsToBase <= 1 && not upstreamBranch) = xs
        | otherwise = init xs <> [setAdds Adds {count = line.addsToBase, side, tip = line.merged} (last xs)]
      where
        upstreamBranch = "upstream/" `T.isPrefixOf` line.ref
        side = if upstreamBranch || "upstream-pr/" `T.isPrefixOf` line.ref then UpstreamSide else ForkSide


-- | A pull request item with what this fork adds; other items as they
-- are.
setExtra :: Extra -> Change -> Change
setExtra e = \case
    PullChange {number, title, adds} -> PullChange {number, title, extra = Just e, adds}
    other -> other


-- | A pull request item with what its line adds to the base release.
setAdds :: Adds -> Change -> Change
setAdds a = \case
    PullChange {number, title, extra} -> PullChange {number, title, extra, adds = Just a}
    other -> other


-- | One line of the switches file.
data SwitchLine = SwitchLine
    { lineNumber :: Int
    , number :: ImportedNumber
    , switch :: ForgeNumber -> Switch
    }


-- | Read the switches file: one setting per line, @#@ starting a
-- comment:
--
-- > undo <PR> LARP_<NAME>=<value> | <area>
-- > try <PR> LARP_<NAME>=<value> | <what it does> | <what to watch for>
parseSwitches :: Text -> Text -> Either ChangesError [SwitchLine]
parseSwitches name text = sequence [one n line | (n, raw) <- zip [1 ..] (T.lines text), let line = T.strip (T.takeWhile (/= '#') raw), not (T.null line)]
  where
    one n line = case map T.strip (T.splitOn "|" line) of
        head' : texts
            | [kind, pr, setting] <- T.words head'
            , Just number <- digits pr
            , (var, eq) <- T.breakOn "=" setting
            , Just value <- T.stripPrefix "=" eq
            , validVar var
            , not (T.null value)
            , not (any T.null texts) ->
                case (kind, texts) of
                    ("undo", [area]) -> Right $ SwitchLine n number $ \f -> Switch {kind = Undo area, number = f, variable = var, value}
                    ("try", [what, watch]) -> Right $ SwitchLine n number $ \f -> Switch {kind = Try what watch, number = f, variable = var, value}
                    _ -> bad n
        _ -> bad n
    bad n =
        Left $
            SwitchesLine name n "not 'undo <PR> LARP_<NAME>=<value> | <area>' or 'try <PR> LARP_<NAME>=<value> | <what it does> | <what to watch for>'"
    digits t
        | not (T.null t) && T.all isDigit t = ImportedNumber <$> readMaybe (T.unpack t)
        | otherwise = Nothing
    validVar var = case T.stripPrefix "LARP_" var of
        Just rest -> not (T.null rest) && T.all (\c -> isUpper c || isDigit c || c == '_') rest && T.all (< '\128') rest
        Nothing -> False


-- | The settings whose pull request the snapshot carries, with their line
-- numbers.
applicableSwitches :: Site -> Set ForgeNumber -> [SwitchLine] -> [(Int, Switch)]
applicableSwitches site carried parsed =
    [ (s.lineNumber, s.switch onForge)
    | s <- parsed
    , let onForge = toForge site.shift s.number
    , Set.member onForge carried
    ]


git :: Text -> Eff es (Either GitFailure a) -> ExceptT ChangesError (Eff es) a
git what call = ExceptT $ either (Left . ChangesGit what) Right <$> call


fromForge :: Text -> Eff es (Either ApiFailure a) -> ExceptT ChangesError (Eff es) a
fromForge what call = ExceptT $ either (Left . ChangesForge what) Right <$> call
