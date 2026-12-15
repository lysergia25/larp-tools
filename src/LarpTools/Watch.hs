{- | @larp-tools watch@: what is new on the pull requests we care about since
the last check. Ours are the fork owner's pull requests into upstream;
the watchlist and the command line add others. Only threads the forge
lists as updated since the last check are read. For each: new comments,
reviews and diff-line comments by others, pushes by others, state changes
with who made them, and a head that moved past our last approval or
change request (or past the sha in the thread's watchlist note). Our open
pull requests are also checked for conflicts on every run: a conflict is
two false @mergeable@ reads in a row, and a first false read is reported
as unknown. On GitHub their merge readiness (review decision, merge state
status) is read too, and a change from the last read is reported. A wait
ends on the news its 'Wake' names, and never on our own push, close,
merge or reopen; the rest stays unreported until a report is printed.
-}
module LarpTools.Watch
    ( -- * Input
      WatchInput (..)
    , WatchlistEntry (..)
    , parseWatchlist
    , lookBack

      -- * One check
    , watchOnce
    , Checked (..)
    , windowStart
    , pollPlan
    , isOurs
    , Observed (..)
    , ObservedThread (..)
    , ObservedPull (..)
    , diffState
    , reviewsToExpand
    , ourLatestReview
    , headCheck
    , WatchReport (..)
    , ThreadNews (..)
    , Whose (..)
    , WatchItem (..)
    , Activity (..)
    , LineRef (..)
    , StateChange (..)
    , Actor (..)
    , HeadBase (..)
    , HeadWhy (..)
    , MergeLine (..)
    , Mergeability (..)
    , ReadinessLine (..)
    , ReadinessChange (..)
    , readinessLines
    , WatchError (..)
    , describeWatchError
    , watchExitCode

      -- * Output
    , renderWatch
    , renderReviewState

      -- * Waiting
    , conflictSet
    , wakes
    , wakeFor
    , newsWakes
    , byUs
    , Waiting (..)
    , waitForNews
    , transientWatchError
    , retryDelay
    ) where

import Control.Applicative ((<|>))
import Control.Monad (forM)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Char (isAlphaNum)
import Data.Foldable (toList)
import Data.List (mapAccumL, sort, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, nominalDay)
import Data.Tuple (swap)
import Effectful (Eff, (:>))
import Numeric.Natural (Natural)
import Text.Read (readMaybe)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import LarpTools.Forge.Effect.Issues (Issues, listUpdatedSince)
import LarpTools.Forge.Effect.Pulls (Pulls, getPull, getReadiness, listPulls)
import LarpTools.Forge.Effect.Reviews (Reviews, listReviewComments, listReviews)
import LarpTools.Forge.Effect.Server (Server, getCurrentUser)
import LarpTools.Forge.Effect.Timeline (Timeline, getTimeline)
import LarpTools.Forge.Error (ApiFailure (..), describeApiFailure)
import LarpTools.Forge.Issue (Thread (..), ThreadKind (..), ThreadState (..))
import LarpTools.Forge.Pull
    ( BranchHead (..)
    , Head (..)
    , MergeState (..)
    , MergeStatus
    , PrState (..)
    , PullFilter (..)
    , PullQuery (..)
    , PullRequest (..)
    , Readiness (..)
    , ReviewDecision
    , mergeStatusName
    , reviewDecisionName
    )
import LarpTools.Forge.Review
    ( PostedLine (..)
    , Review (..)
    , ReviewComment (..)
    , ReviewId
    , ReviewState (..)
    , Reviewer (..)
    , reviewStateName
    )
import LarpTools.Forge.Timeline (Push (..), TimelineEntry (..), TimelineEvent (..))
import LarpTools.Forge.Transport (Transport (..), transientTransport)
import LarpTools.Forge.Types
    ( BranchName (..)
    , ForgeNumber (..)
    , Login (..)
    , RepoRef
    , Sha
    , ShaPrefix
    , mkShaPrefix
    , renderShaPrefix
    , renderTimestamp
    , shaHasPrefix
    , shortSha
    )
import LarpTools.Styled (Emphasis (..), Styled, emphasise, plain, styledLines)
import LarpTools.Watch.State (SeenKey (..), WatchState (..), isSeen, markSeen)
import LarpTools.Watch.Wake (Wake (..))


-- | What a check needs besides the forge and the remembered state.
data WatchInput = WatchInput
    { repo :: RepoRef
    -- ^ Upstream, where the pull requests are.
    , owner :: Login
    -- ^ Whose pull requests are ours: the fork's owner.
    , watchlist :: [WatchlistEntry]
    , extra :: [ForgeNumber]
    -- ^ Threads named on the command line.
    , now :: UTCTime
    -- ^ When this check starts; the next check looks back to it.
    , sinceOverride :: Maybe UTCTime
    -- ^ Look back to this time instead of the last check's start.
    }
    deriving stock (Eq, Show)


-- | A watchlist line: a thread others opened that we follow, and the
-- commit its note names, if any.
data WatchlistEntry = WatchlistEntry
    { number :: ForgeNumber
    , noteSha :: Maybe ShaPrefix
    }
    deriving stock (Eq, Show)


-- | A watchlist file: one thread number first on a line, the rest a note;
-- lines that do not start with a digit (comments, blanks) are skipped. A
-- note's sha is its first word of 8 or more lowercase hex digits, once
-- punctuation around the word is dropped.
parseWatchlist :: Text -> [WatchlistEntry]
parseWatchlist = mapMaybe entry . T.lines
  where
    entry line = case T.words line of
        first : rest
            | Just n <- readMaybe (T.unpack first) ->
                Just WatchlistEntry {number = ForgeNumber n, noteSha = listToMaybe $ mapMaybe noteWord rest}
        _ -> Nothing
    noteWord w =
        let core = T.dropAround (not . isAlphaNum) w
         in if T.length core >= 8 then either (const Nothing) Just $ mkShaPrefix core else Nothing


-- | How far the first check looks back: a day.
lookBack :: NominalDiffTime
lookBack = nominalDay


-- | What one check found.
data WatchReport = WatchReport
    { since :: UTCTime
    -- ^ The check covered what happened from here on.
    , watched :: [ForgeNumber]
    , threads :: [ThreadNews]
    -- ^ Only threads with news, by number.
    , merges :: [MergeLine]
    -- ^ Our open pull requests that conflict or may.
    , readiness :: Maybe [ReadinessLine]
    -- ^ Our open pull requests whose merge readiness changed since the
    -- last read; 'Nothing' on a forge that cannot tell it (Forgejo).
    }
    deriving stock (Eq, Show)


-- | A thread's news, in the order it is printed.
data ThreadNews = ThreadNews
    { number :: ForgeNumber
    , whose :: Whose
    , items :: NonEmpty WatchItem
    }
    deriving stock (Eq, Show)


-- | Whose a thread is, as 'isOurs' tells.
data Whose
    = -- | One of the fork owner's pull requests.
      Ours
    | -- | A watched thread of someone else's, or an issue.
      NotOurs
    deriving stock (Eq, Show, Bounded, Enum)


-- | One piece of news.
data WatchItem
    = NewComment Activity
    | NewReview ReviewState Activity
    | NewLineComment LineRef Activity
    | -- | Someone pushed to the head: not the signed-in user, nor a bot.
      NewPush UTCTime Actor Push
    | -- | The head is no longer the commit we last looked at.
      HeadMoved HeadBase Sha HeadWhy
    | StateChanged StateChange UTCTime Actor
    deriving stock (Eq, Show)


-- | Who pushed or changed a thread's state.
data Actor
    = -- | The fork owner, or the user the token signs in as: our own act,
      -- reported but never ending a wait.
      Us Login
    | Them Login
    | -- | The forge did not say.
      Unnamed
    deriving stock (Eq, Show)


-- | Who said what, when.
data Activity = Activity
    { at :: UTCTime
    , author :: Login
    , body :: Text
    }
    deriving stock (Eq, Show)


-- | Where a diff-line comment sits.
data LineRef = LineRef
    { path :: Text
    , line :: PostedLine
    }
    deriving stock (Eq, Show)


-- | A thread's state change, from its timeline.
data StateChange
    = WasClosed
    | WasMerged
    | WasReopened
    deriving stock (Eq, Show, Bounded, Enum)


-- | The commit a moved head is compared with.
data HeadBase
    = -- | The commit of our latest review.
      ReviewBase Sha
    | -- | The sha in the thread's watchlist note.
      NoteBase ShaPrefix
    deriving stock (Eq, Show)


-- | Why the head's move matters.
data HeadWhy
    = SinceOurReview ReviewState
    | SinceNoteSha
    deriving stock (Eq, Show)


-- | One of our open pull requests whose last @mergeable@ read was false.
data MergeLine = MergeLine
    { number :: ForgeNumber
    , title :: Text
    , base :: BranchName
    , mergeability :: Mergeability
    }
    deriving stock (Eq, Show)


-- | One of our open pull requests whose merge readiness changed.
data ReadinessLine = ReadinessLine
    { number :: ForgeNumber
    , title :: Text
    , change :: ReadinessChange
    }
    deriving stock (Eq, Show)


-- | What changed, from the last read to this one.
data ReadinessChange
    = -- | The review decision; 'Nothing' is none.
      DecisionChanged (Maybe ReviewDecision) (Maybe ReviewDecision)
    | StatusChanged MergeStatus MergeStatus
    deriving stock (Eq, Show)


-- | Two false reads in a row conflict; one may be the forge still working
-- it out.
data Mergeability
    = Conflicting
    | Unknown
    deriving stock (Eq, Show, Bounded, Enum)


-- | Why a check failed. The state is left as it was, so the next check
-- covers the same window.
data WatchError
    = WatchApi ApiFailure
    | WatchStateUnreadable Text
    | WatchStateUnwritable Text
    deriving stock (Eq, Show)


-- | One line for a person.
describeWatchError :: WatchError -> Text
describeWatchError = \case
    WatchApi failure -> describeApiFailure failure
    WatchStateUnreadable why -> "the watch state cannot be read: " <> why
    WatchStateUnwritable why -> "the watch state cannot be written: " <> why


-- | The exit code for each failure.
watchExitCode :: WatchError -> Int
watchExitCode = \case
    WatchApi _ -> 1
    WatchStateUnreadable _ -> 1
    WatchStateUnwritable _ -> 1


-- | Run one check from the remembered state; the report and the state to
-- remember next. Facts are gathered in two rounds, each planned by a pure
-- function over what the round before found; 'diffState' then decides
-- everything from the gathered facts.
watchOnce
    :: (Pulls :> es, Issues :> es, Timeline :> es, Reviews :> es, Server :> es)
    => WatchInput
    -> WatchState
    -> Eff es (Either WatchError Checked)
watchOnce input state = runExceptT $ do
    me <- api getCurrentUser
    open <- api $ listPulls input.repo PullQuery {state = OnlyOpen, poster = Just input.owner, headBranch = Nothing}
    readiness <- api $ getReadiness input.repo $ sort $ map (.number) open
    updated <- api $ listUpdatedSince input.repo since
    let (_, polled) = pollPlan input open updated
    observed <- forM polled $ observeThread input me since state
    pure $ diffState input state Observed {me, since, open, readiness, updated, threads = observed}
  where
    since = windowStart input state


-- | Where a check's window starts: @--since@, else the last check's start,
-- else 'lookBack' before now.
windowStart :: WatchInput -> WatchState -> UTCTime
windowStart input state =
    fromMaybe (fromMaybe (addUTCTime (negate lookBack) input.now) state.since) input.sinceOverride


-- | The watched threads (ours, open or updated; the watchlist's; the
-- command line's), and those of them the forge lists as updated, by
-- number: only those are read further.
pollPlan :: WatchInput -> [PullRequest] -> [Thread] -> ([ForgeNumber], [Thread])
pollPlan input open updated = (watched, polled)
  where
    ours = map (.number) open <> [t.number | t <- updated, isOurs input t]
    watched = Set.toList $ Set.fromList $ ours <> map (.number) input.watchlist <> input.extra
    polled = sortOn (.number) [t | t <- updated, t.number `elem` watched]


-- | Whether a thread is ours: a pull request the fork owner opened.
isOurs :: WatchInput -> Thread -> Bool
isOurs input t = t.kind == PullThread && t.author == input.owner


-- | Everything a check gathered.
data Observed = Observed
    { me :: Login
    , since :: UTCTime
    , open :: [PullRequest]
    -- ^ Our open pull requests.
    , readiness :: Maybe (Map.Map ForgeNumber Readiness)
    -- ^ Theirs, as read; 'Nothing' where the forge cannot tell.
    , updated :: [Thread]
    , threads :: [ObservedThread]
    -- ^ The polled threads, by number.
    }


-- | One polled thread: its timeline in the window and, for a pull request,
-- its reviews.
data ObservedThread = ObservedThread
    { thread :: Thread
    , timeline :: [TimelineEntry]
    , pull :: Maybe ObservedPull
    }


-- | A pull request's reviews, the diff-line comments of the reviews worth
-- reading, and the pull request itself when its head must be compared.
data ObservedPull = ObservedPull
    { reviews :: [Review]
    , comments :: Map.Map ReviewId [ReviewComment]
    , current :: Maybe PullRequest
    }


-- | Gather one thread's facts; which reviews to expand and whether to read
-- the head are decided by 'reviewsToExpand' and 'headCheck'.
observeThread
    :: (Pulls :> es, Timeline :> es, Reviews :> es)
    => WatchInput
    -> Login
    -> UTCTime
    -> WatchState
    -> Thread
    -> ExceptT WatchError (Eff es) ObservedThread
observeThread input me since state thread = do
    timeline <- api $ getTimeline input.repo n since
    pull <- case thread.kind of
        IssueThread -> pure Nothing
        PullThread -> do
            reviews <- api $ listReviews input.repo n
            comments <- forM (reviewsToExpand me since state reviews) $ \r ->
                (r,) <$> api (listReviewComments input.repo n r)
            current <-
                if thread.state == ThreadOpen && isJust (headCheck input.watchlist n $ ourLatestReview me reviews)
                    then Just <$> api (getPull input.repo n)
                    else pure Nothing
            pure $ Just ObservedPull {reviews, comments = Map.fromList comments, current}
    pure ObservedThread {thread, timeline, pull}
  where
    n = thread.number


-- | One check's report, and the state to remember after it: which one
-- depends on whether the report is printed.
data Checked = Checked
    { report :: WatchReport
    , printed :: WatchState
    -- ^ Once the report is printed: its news reported, and the next window
    -- starting at this check.
    , held :: WatchState
    -- ^ When it is not: nothing reported, and the next window starting
    -- where this one did, so the next check finds this news again; only
    -- the @mergeable@ reads move on, and readiness is remembered only for
    -- pull requests read for the first time. With no news, the same as
    -- 'printed'.
    }
    deriving stock (Eq, Show)


-- | Decide the report and the next states from what a check gathered.
diffState :: WatchInput -> WatchState -> Observed -> Checked
diffState input state observed =
    Checked
        { report = WatchReport {since = observed.since, watched, threads, merges, readiness}
        , printed = state' {since = Just input.now, lastMergeable = mergeable, lastReadiness = ready}
        , held =
            state
                { since = Just $ if null threads then input.now else observed.since
                , lastMergeable = mergeable
                , lastReadiness = Map.union (Map.intersection state.lastReadiness ready) ready
                }
        }
  where
    (watched, _) = pollPlan input observed.open observed.updated
    (news, state') = mapAccumL' (threadNews input observed.me observed.since) state observed.threads
    threads = concat news
    (merges, mergeable) = mergeLines state.lastMergeable observed.open
    (readiness, ready) = readinessLines state.lastReadiness observed.open observed.readiness


-- | A thread's news and the state after reporting it.
threadNews :: WatchInput -> Login -> UTCTime -> WatchState -> ObservedThread -> ([ThreadNews], WatchState)
threadNews input me since state observed = (map (ThreadNews n whose) $ toList $ NE.nonEmpty items, state')
  where
    n = observed.thread.number
    whose = if isOurs input observed.thread then Ours else NotOurs
    fromTimeline =
        timelineItems input.owner me $ filter (not . isSeen state . SeenTimeline . (.entryId)) observed.timeline
    (reviewItems, reviewKeys) = maybe ([], []) (reviewNews me since state) observed.pull
    (moved, heads) = case observed.pull of
        Just p | Just current <- p.current -> headMoved input state n (ourLatestReview me p.reviews) current
        _ -> (Nothing, state.reportedHeads)
    items =
        [i | (_, i@(NewComment _)) <- fromTimeline]
            <> reviewItems
            <> [i | (_, i@NewPush {}) <- fromTimeline]
            <> toList moved
            <> [i | (_, i@StateChanged {}) <- fromTimeline]
    state' = markSeen (map fst fromTimeline <> reviewKeys) state {reportedHeads = heads}


-- | The timeline's news with the key that marks each reported: others'
-- comments and pushes, and every state change; a push or state change by
-- the fork owner or the signed-in user is ours ('Us').
timelineItems :: Login -> Login -> [TimelineEntry] -> [(SeenKey, WatchItem)]
timelineItems owner me = mapMaybe $ \e ->
    (SeenTimeline e.entryId,) <$> case e.event of
        CommentAdded body | Just who <- e.actor, others me who -> Just $ NewComment $ Activity e.at who body
        HeadPushed push | maybe True (others me) e.actor -> Just $ NewPush e.at (actor e.actor) push
        StateClosed -> Just $ StateChanged WasClosed e.at (actor e.actor)
        StateMerged -> Just $ StateChanged WasMerged e.at (actor e.actor)
        StateReopened -> Just $ StateChanged WasReopened e.at (actor e.actor)
        _ -> Nothing
  where
    actor = \case
        Nothing -> Unnamed
        Just who
            | who == owner || who == me -> Us who
            | otherwise -> Them who


-- | Others' reviews submitted in the window and not reported before, by
-- user.
freshReviews :: Login -> UTCTime -> WatchState -> [Review] -> [(Review, Login)]
freshReviews me since state reviews =
    [ (r, who)
    | r <- reviews
    , isSubmitted r.state
    , ByUser who <- [r.reviewer]
    , others me who
    , maybe False (>= since) r.submittedAt
    , not $ isSeen state $ SeenReview r.reviewId
    ]


-- | The fresh reviews that hold diff-line comments: those are read.
reviewsToExpand :: Login -> UTCTime -> WatchState -> [Review] -> [ReviewId]
reviewsToExpand me since state reviews =
    [r.reviewId | (r, _) <- freshReviews me since state reviews, r.codeComments > 0]


-- | Others' fresh reviews and their diff-line comments, with the keys that
-- mark them reported.
reviewNews :: Login -> UTCTime -> WatchState -> ObservedPull -> ([WatchItem], [SeenKey])
reviewNews me since state observed = (concatMap fst perReview, concatMap snd perReview)
  where
    perReview =
        [ ( NewReview r.state (Activity (fromMaybe since r.submittedAt) who r.body)
                : [NewLineComment (LineRef c.path c.line) (Activity c.createdAt c.author c.body) | c <- comments]
          , SeenReview r.reviewId : map (SeenLine . (.commentId)) comments
          )
        | (r, who) <- freshReviews me since state observed.reviews
        , let comments =
                [ c
                | c <- Map.findWithDefault [] r.reviewId observed.comments
                , others me c.author
                , not $ isSeen state $ SeenLine c.commentId
                ]
        ]


-- | Our latest submitted review; of two at the same second, the later id.
ourLatestReview :: Login -> [Review] -> Maybe Review
ourLatestReview me reviews =
    listToMaybe $
        sortOn
            (\r -> Down (r.submittedAt, r.reviewId))
            [r | r <- reviews, r.reviewer == ByUser me, isSubmitted r.state]


-- | Submitted, as opposed to pending or a bare request.
isSubmitted :: ReviewState -> Bool
isSubmitted = (`elem` [Approved, ChangesRequested, Commented])


-- | What a pull request's head is compared with, and why, if anything:
-- the commit of our latest review when it approved or asked for changes
-- (or the note's sha if that review has no commit); with a note sha, the
-- commit of a latest review that only commented, or the note's sha when
-- we have no review.
headCheck :: [WatchlistEntry] -> ForgeNumber -> Maybe Review -> Maybe (HeadBase, HeadWhy)
headCheck watchlist n ours = case ours of
    Just r
        | r.state `elem` [ChangesRequested, Approved] -> case (r.commit, note) of
            (Just sha, _) -> Just (ReviewBase sha, SinceOurReview r.state)
            (Nothing, Just s) -> Just (NoteBase s, SinceNoteSha)
            (Nothing, Nothing) -> Nothing
        | Just _ <- note -> (,SinceOurReview r.state) . ReviewBase <$> r.commit
    Nothing | Just s <- note -> Just (NoteBase s, SinceNoteSha)
    _ -> Nothing
  where
    note = listToMaybe [s | e <- watchlist, e.number == n, Just s <- [e.noteSha]]


-- | A head that moved past what we last looked at, reported once per new
-- head, and the reported heads after.
headMoved
    :: WatchInput -> WatchState -> ForgeNumber -> Maybe Review -> PullRequest -> (Maybe WatchItem, Map.Map ForgeNumber Sha)
headMoved input state n ours pull = case headCheck input.watchlist n ours of
    Just (base, why)
        | pull.state == Open
        , not (matches base headSha)
        , Map.lookup n state.reportedHeads /= Just headSha ->
            (Just $ HeadMoved base headSha why, Map.insert n headSha state.reportedHeads)
    _ -> (Nothing, state.reportedHeads)
  where
    headSha = case pull.head of
        FromBranch b -> b.sha
        FrozenImport sha -> sha
        HeadRepoGone _ sha -> sha
    matches base sha = case base of
        ReviewBase b -> b == sha
        NoteBase p -> shaHasPrefix p sha


-- | Our open pull requests' merge lines, and every one's read to remember.
-- A read the forge has not worked out yet ('MergeNotComputed') is no line
-- and keeps the read before it.
mergeLines :: Map.Map ForgeNumber Bool -> [PullRequest] -> ([MergeLine], Map.Map ForgeNumber Bool)
mergeLines previous open =
    ( [ MergeLine
            { number = p.number
            , title = p.title
            , base = p.baseRef
            , mergeability = if Map.lookup p.number previous == Just False then Conflicting else Unknown
            }
      | p <- sortOn (.number) open
      , p.mergeable == HasConflicts
      ]
    , Map.fromList $ concatMap known open
    )
  where
    known p = case p.mergeable of
        MergesCleanly -> [(p.number, True)]
        HasConflicts -> [(p.number, False)]
        MergeNotComputed -> [(p.number, b) | Just b <- [Map.lookup p.number previous]]


-- | Our open pull requests' readiness lines, and every one's readiness to
-- remember. A pull request read for the first time has no line; a status
-- GitHub has not worked out ('Nothing') is no line and keeps the one
-- before it. Where the forge cannot tell readiness: no lines, and nothing
-- to remember.
readinessLines
    :: Map.Map ForgeNumber Readiness
    -> [PullRequest]
    -> Maybe (Map.Map ForgeNumber Readiness)
    -> (Maybe [ReadinessLine], Map.Map ForgeNumber Readiness)
readinessLines _ _ Nothing = (Nothing, Map.empty)
readinessLines previous open (Just answered) =
    ( Just
        [ ReadinessLine {number = p.number, title = p.title, change}
        | p <- sortOn (.number) open
        , Just old <- [Map.lookup p.number previous]
        , Just new <- [Map.lookup p.number answered]
        , change <-
            [DecisionChanged old.decision new.decision | old.decision /= new.decision]
                <> [StatusChanged a b | Just a <- [old.status], Just b <- [new.status], a /= b]
        ]
    , Map.fromList
        [ (p.number, remembered)
        | p <- open
        , let old = Map.lookup p.number previous
        , Just remembered <- [maybe old (Just . keepStatus old) (Map.lookup p.number answered)]
        ]
    )
  where
    keepStatus old new = new {status = new.status <|> (old >>= (.status))}


-- | Someone other than us, and not a bot account.
others :: Login -> Login -> Bool
others me who = who /= me && not ("[bot]" `T.isSuffixOf` who.unLogin)


-- | A forge call, failing the check on a failure.
api :: Eff es (Either ApiFailure a) -> ExceptT WatchError (Eff es) a
api call = ExceptT $ either (Left . WatchApi) Right <$> call


-- | 'Data.List.mapAccumL' with the result first.
mapAccumL' :: (s -> a -> (b, s)) -> s -> [a] -> ([b], s)
mapAccumL' f s0 xs = swap $ mapAccumL (\s x -> swap $ f s x) s0 xs


-- | The report as the lines the old @pr-watch.sh@ printed: a @== #N@
-- section per thread with news, or @nothing new since ...@; then, when any
-- of our open pull requests' readiness changed, a @== merge readiness@
-- section; then, when any may conflict, a @== merge conflicts@ section.
-- A thread's @== #N@ and a @CONFLICTS@ are marked as what to look at.
renderWatch :: WatchReport -> Styled
renderWatch report = styledLines $ threadLines <> readinessSection <> mergeSection
  where
    threadLines
        | null report.threads =
            [ plain $
                "nothing new since "
                    <> time report.since
                    <> " (watched: "
                    <> T.unwords (map number report.watched)
                    <> ")"
            ]
        | otherwise = concat [emphasise Focus ("== #" <> number t.number) : map (plain . item) (toList t.items) | t <- report.threads]
    readinessSection = case report.readiness of
        Just ls@(_ : _) -> "== merge readiness" : map (plain . readinessLine) ls
        _ -> []
    readinessLine r =
        "#"
            <> number r.number
            <> " "
            <> ( case r.change of
                    DecisionChanged a b -> "review decision " <> decisionText a <> " -> " <> decisionText b
                    StatusChanged a b -> "merge state " <> mergeStatusName a <> " -> " <> mergeStatusName b
               )
            <> ": "
            <> T.take 60 r.title
    decisionText = maybe "none" reviewDecisionName
    mergeSection
        | null report.merges = []
        | otherwise = "== merge conflicts" : map merge report.merges
    merge m =
        plain ("#" <> number m.number <> " ")
            <> ( case m.mergeability of
                    Conflicting -> emphasise Focus "CONFLICTS" <> plain (" with " <> m.base.unBranchName)
                    Unknown -> "mergeability unknown (ask again)"
               )
            <> plain (": " <> T.take 60 m.title)
    item = \case
        NewComment a -> "comment " <> time a.at <> " " <> a.author.unLogin <> ": " <> oneLine 400 a.body
        NewReview state a ->
            "review " <> time a.at <> " " <> a.author.unLogin <> " " <> renderReviewState state <> ": " <> oneLine 300 a.body
        NewLineComment ref a ->
            "line " <> time a.at <> " " <> a.author.unLogin <> " " <> lineRef ref <> ": " <> oneLine 300 a.body
        NewPush at who push ->
            "push "
                <> time at
                <> " "
                <> actorText who
                <> ": "
                <> T.pack (show $ length push.commits)
                <> " commit(s)"
                <> (if push.forced then ", forced" else "")
        HeadMoved base sha why ->
            "head moved " <> baseText base <> " -> " <> shortSha sha <> " " <> whyText why
        StateChanged change at who ->
            "state " <> changeText change <> " " <> time at <> " by " <> actorText who
    lineRef ref = case ref.line of
        OnNewLine l -> ref.path <> ":" <> T.pack (show l)
        OnOldLine l -> ref.path <> ":" <> T.pack (show l) <> " (old)"
        OnFile -> ref.path <> " (file)"
        OnUnknownLine -> ref.path <> " (line unknown)"
    baseText = \case
        ReviewBase sha -> shortSha sha
        NoteBase p -> T.take 8 $ renderShaPrefix p
    whyText = \case
        SinceOurReview state -> "since our " <> renderReviewState state
        SinceNoteSha -> "since the sha in our note"
    actorText = \case
        Us who -> who.unLogin
        Them who -> who.unLogin
        Unnamed -> "?"
    changeText = \case
        WasClosed -> "closed"
        WasMerged -> "merged"
        WasReopened -> "reopened"
    number n = T.pack $ show n.unForgeNumber
    oneLine limit = T.take limit . T.replace "\n" " " . T.replace "\r" ""
    time = renderTimestamp


-- | A review state as the watch lines name it.
renderReviewState :: ReviewState -> Text
renderReviewState = reviewStateName


-- | Our open pull requests that conflict now (not the unknown ones).
conflictSet :: WatchReport -> Set ForgeNumber
conflictSet report = Set.fromList [m.number | m <- report.merges, m.mergeability == Conflicting]


-- | Whether a check ends a wait, at the level 'wakeFor' gives: a thread's
-- news that 'newsWakes'; a readiness line, unless the level is
-- 'WakeOurs'; or, after the first check, a pull request that conflicts and
-- did not at the previous check. A conflict that stands or clears does not
-- wake.
wakes :: Wake -> Maybe (Set ForgeNumber) -> WatchReport -> Bool
wakes wake previous report =
    any (newsWakes level) report.threads
        || (level /= WakeOurs && maybe False (not . null) report.readiness)
        || maybe False (not . (conflictSet report `Set.isSubsetOf`)) previous
  where
    level = wakeFor wake report


-- | The level a report is waited on at: 'WakeDecisions' needs the forge's
-- readiness; where it cannot tell (Forgejo), 'WakeOurs'.
wakeFor :: Wake -> WatchReport -> Wake
wakeFor wake report = case (wake, report.readiness) of
    (WakeDecisions, Nothing) -> WakeOurs
    _ -> wake


-- | Whether a thread's news ends a wait. Our own push or state change
-- never does ('byUs'). Of the rest: with 'WakeAll' any; with 'WakeOurs'
-- any on our pull requests, and on others' threads a state change or a
-- moved head; with 'WakeDecisions' on our pull requests only a state
-- change, and on others' threads as 'WakeOurs'.
newsWakes :: Wake -> ThreadNews -> Bool
newsWakes wake news = any wakesOn news.items
  where
    wakesOn item
        | byUs item = False
        | otherwise = case (wake, news.whose) of
            (WakeAll, _) -> True
            (WakeOurs, Ours) -> True
            (WakeDecisions, Ours) -> isStateChange item
            (_, NotOurs) -> isStateChange item || isHeadMoved item
    isStateChange = \case
        StateChanged {} -> True
        _ -> False
    isHeadMoved = \case
        HeadMoved {} -> True
        _ -> False


-- | Our own act: a push or a state change by 'Us'.
byUs :: WatchItem -> Bool
byUs = \case
    NewPush _ (Us _) _ -> True
    StateChanged _ _ (Us _) -> True
    _ -> False


-- | How a wait treats quiet checks and failed ones.
data Waiting e m = Waiting
    { keep :: WatchState -> m (Either e ())
    -- ^ Remember the state after a check.
    , pause :: m ()
    -- ^ Between quiet checks.
    , transient :: e -> Bool
    -- ^ Whether a failure may pass if the check is tried again.
    , beforeRetry :: Int -> e -> m ()
    -- ^ Before the n-th retry in a row (from 1) after that failure: say
    -- so, and wait.
    }


-- | Check, pause, and check again until a check 'wakes' or fails for
-- good; return that check's report, to be printed. Each check's state is
-- kept before the next: 'printed' for the one that wakes, 'held' for a
-- quiet one, so its news is reported by the check that wakes. A
-- transient failure is tried again (the count of retries in a row starts
-- over after a check that worked); the conflicts compared are those of
-- the last check that worked. A state that cannot be kept ends the wait.
waitForNews :: (Monad m) => Wake -> Waiting e m -> m (Either e Checked) -> m (Either e WatchReport)
waitForNews wake waiting check = go Nothing 0
  where
    go previous retries = check >>= either (failed previous retries) (decide previous)
    failed previous retries e
        | waiting.transient e = waiting.beforeRetry (retries + 1) e >> go previous (retries + 1)
        | otherwise = pure $ Left e
    decide previous checked
        | wakes wake previous checked.report = (checked.report <$) <$> waiting.keep checked.printed
        | otherwise =
            waiting.keep checked.held >>= \case
                Left e -> pure $ Left e
                Right () -> waiting.pause >> go (Just $ conflictSet checked.report) 0


-- | A failure the next try may not meet: no connection to the host (but
-- a failed TLS handshake), or a gateway error (502, 503, 504) the
-- request's own retries outlasted. A challenge, a refusal or a broken
-- state file is not.
transientWatchError :: WatchError -> Bool
transientWatchError = \case
    WatchApi (Network _ transport) -> transientTransport transport.problem
    WatchApi (ServerError _ code) -> code `elem` [502, 503, 504]
    WatchApi _ -> False
    WatchStateUnreadable _ -> False
    WatchStateUnwritable _ -> False


-- | Seconds before the n-th retry in a row: 15, doubling, at most the
-- larger of the wait between checks and five minutes.
retryDelay :: Natural -> Int -> Natural
retryDelay waitSeconds n = min (max waitSeconds 300) (15 * 2 ^ min 10 (max 0 (n - 1)))
