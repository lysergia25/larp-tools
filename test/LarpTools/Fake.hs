{- | In-memory interpreters for every effect: a 'World' the test builds,
answered the way the forge answers (a missing object is 'NotFound' at the
same path the real interpreter would ask). The world lives in a state
effect, so what a program writes it can read back, and every call is
logged as a typed 'FakeCall'. A 'World' with 'blockedBy' set fails every
API call with that failure, as a challenged host does. The world also
holds the downloads (by URL), a local disk ('files') and a local git
history ('commits'), so release commands run end to end in memory.
-}
module LarpTools.Fake
    ( World (..)
    , emptyWorld
    , onGitHub
    , FakeCall (..)
    , FakeForge
    , runFake
    , runPullsFake
    , runReviewsFake
    , runIssuesFake
    , runTimelineFake
    , runReviewWritesFake
    , runPullWritesFake
    , runCommentWritesFake
    , runReviewerWritesFake
    , WriteQuirk (..)
    , runReleasesFake
    , runRefsFake
    , runReleaseWritesFake
    , runRefWritesFake
    , runPackagesFake
    , runPackageWritesFake
    , runDownloadsFake
    , runFilesFake
    , runServerFake
    , runGitFake
    , runLogCollect
    , assetUrl
    , fakeBase
    , StoredVersion (..)
    ) where

import Control.Applicative ((<|>))
import Data.ByteString (ByteString)
import Data.Either (fromRight)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret_, reinterpret_)
import Effectful.State.Static.Local (State, get, modify, runState)

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import LarpTools.Files (FileFailure (..), Files (..))
import LarpTools.Forge.Effect.CommentWrites (CommentWrites (..))
import LarpTools.Forge.Effect.Downloads (Downloads (..))
import LarpTools.Forge.Effect.Issues (Issues (..))
import LarpTools.Forge.Effect.PackageWrites (PackageWrites (..))
import LarpTools.Forge.Effect.Packages (Packages (..))
import LarpTools.Forge.Effect.PullWrites (PullWrites (..))
import LarpTools.Forge.Effect.Pulls (Pulls (..))
import LarpTools.Forge.Effect.RefWrites (RefWrites (..))
import LarpTools.Forge.Effect.Refs (Refs (..))
import LarpTools.Forge.Effect.ReleaseWrites (ReleaseWrites (..))
import LarpTools.Forge.Effect.Releases (Releases (..))
import LarpTools.Forge.Effect.ReviewWrites (ReviewWrites (..))
import LarpTools.Forge.Effect.ReviewerWrites (ReviewerWrites (..))
import LarpTools.Forge.Effect.Reviews (Reviews (..))
import LarpTools.Forge.Effect.Server (Server (..))
import LarpTools.Forge.Effect.Timeline (Timeline (..))
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (DownloadFailure (..), renderDownloadUrl)
import LarpTools.Forge.Issue (CommentId (..), IssueComment (..), Thread (..))
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Package (PackageEntry (..), PackageName (..), PackageVersion (..), Quota, packageFileUrl)
import LarpTools.Forge.Pull (BranchHead (..), Head (..), MergeState (..), NewPull (..), PrState (..), PullFilter (..), PullQuery (..), PullRequest (..), Readiness)
import LarpTools.Forge.Release
    ( Asset (..)
    , AssetId (..)
    , AssetName (..)
    , Channel (..)
    , NewRelease (..)
    , Publication (..)
    , Release (..)
    , ReleaseEdit (..)
    , ReleaseId (..)
    )
import LarpTools.Forge.Review
    ( InlineComment (..)
    , NewReview (..)
    , PostedLine (..)
    , Review (..)
    , ReviewComment (..)
    , ReviewCommentId (..)
    , ReviewEvent
    , ReviewId (..)
    , ReviewState (..)
    , Reviewer (..)
    , eventState
    )
import LarpTools.Forge.Timeline (TimelineEntry (..))
import LarpTools.Forge.Types
    ( BaseUrl
    , BranchName (..)
    , ForgeNumber (..)
    , HostId (..)
    , Login (..)
    , Owner (..)
    , RepoRef (..)
    , ServerVersion
    , Sha
    , Tag (..)
    , apiPath
    , mkBaseUrl
    , packagesPath
    , renderRepoRef
    , repoSegments
    )
import LarpTools.Git (Git (..), GitFailure (..))
import LarpTools.IOProblem (IOProblem (..))
import LarpTools.Log (Log (..), LogEvent)
import LarpTools.Pull.Draft (hasDraftPrefix)

import LarpTools.Forge.Pull qualified as P (PullRequest (..))
import LarpTools.Pull.Draft qualified as Draft
import LarpTools.Release.Sha256 (sha256Strict)
import LarpTools.Review.Diff (Side (..), positionExtraLines, positionLine, positionPath, positionSide)


-- | What the fake forge and git remotes hold.
data World = World
    { forge :: ForgeKind
    -- ^ Which forge's ways the writes follow: drafts, review requests.
    , pulls :: Map RepoRef [PullRequest]
    , pullReadiness :: Map (RepoRef, ForgeNumber) Readiness
    -- ^ On GitHub, what a readiness read answers; a number not here is
    -- left out of the answer.
    , diffs :: Map (RepoRef, ForgeNumber) Text
    , reviews :: Map (RepoRef, ForgeNumber) [Review]
    , reviewComments :: Map (RepoRef, ForgeNumber, ReviewId) [ReviewComment]
    , threads :: Map RepoRef [Thread]
    , issueComments :: Map (RepoRef, ForgeNumber) [IssueComment]
    , timelines :: Map (RepoRef, ForgeNumber) [TimelineEntry]
    , releases :: Map RepoRef [Release]
    , version :: Either ApiFailure ServerVersion
    , user :: Either ApiFailure Login
    , remoteHeads :: Map Text Sha
    -- ^ By clone URL; a URL not here fails as git does for a missing repo.
    , tags :: Map (RepoRef, Tag) Sha
    , branches :: Map (RepoRef, BranchName) Sha
    , downloads :: Map Text ByteString
    -- ^ What each download URL serves; a URL not here answers 404.
    , failDownloads :: Map Text DownloadFailure
    , files :: Map FilePath ByteString
    -- ^ The local disk's files, by path.
    , dirs :: Set FilePath
    -- ^ The local disk's folders.
    , commits :: Map Sha ([Sha], Text)
    -- ^ A local repository's commits: parents, and a name for the tree
    -- outside the inputs folder (equal names, equal trees).
    , packages :: Map (Owner, PackageName) [StoredVersion]
    -- ^ Each generic package's versions, newest first.
    , quota :: Either ApiFailure Quota
    , blockedBy :: Maybe ApiFailure
    , failOn :: FakeCall -> Maybe ApiFailure
    -- ^ One kind of call failing while the rest answer.
    , quirks :: [WriteQuirk]
    }


-- | Ways the fake forge's writes go wrong, for read-back tests.
data WriteQuirk
    = -- | A created review stores this body instead.
      StoreBodyAs Text
    | -- | The created review's comment number N (from 1) lands a line lower.
      ShiftComment Int
    | -- | A submitted review ends in this state.
      SubmitAs ReviewState
    | -- | After this many pull request reads, the head moves to the commit.
      MoveHeadAfterReads Int Sha
    | -- | Every write fails so.
      WritesFail ApiFailure
    | -- | A created or edited release stores this body instead.
      StoreReleaseBodyAs Text
    | -- | An uploaded asset serves these bytes added to the file's.
      CorruptUploads ByteString
    | -- | An opened or edited pull request stores this title instead.
      StorePullTitleAs Text
    | -- | The instance knows no draft prefix: no pull request reads as a
      -- draft.
      NoDraftPrefixes
    | -- | A comment stores this body instead.
      StoreCommentBodyAs Text
    | -- | A review request answers as done but stores nothing.
      RequestsIgnored
    | -- | A dismissal answers as done but changes nothing.
      DismissalsIgnored
    deriving stock (Eq, Show)


-- | No objects, a server that answers @/version@ and @/user@ with 404.
emptyWorld :: World
emptyWorld =
    World
        { forge = Forgejo
        , pulls = Map.empty
        , pullReadiness = Map.empty
        , diffs = Map.empty
        , reviews = Map.empty
        , reviewComments = Map.empty
        , threads = Map.empty
        , issueComments = Map.empty
        , timelines = Map.empty
        , releases = Map.empty
        , version = Left $ NotFound $ apiPath ["version"]
        , user = Left $ NotFound $ apiPath ["user"]
        , remoteHeads = Map.empty
        , tags = Map.empty
        , branches = Map.empty
        , downloads = Map.empty
        , failDownloads = Map.empty
        , files = Map.empty
        , dirs = Set.empty
        , commits = Map.empty
        , packages = Map.empty
        , quota = Left $ NotFound $ apiPath ["user", "quota"]
        , blockedBy = Nothing
        , failOn = const Nothing
        , quirks = []
        }


-- | The world following GitHub's ways (drafts as a flag, review requests
-- outside the reviews).
onGitHub :: World -> World
onGitHub world = world {forge = GitHub}


-- | Which operation the code under test asked for, in order.
data FakeCall
    = AskedVersion
    | AskedUser
    | ListedPulls RepoRef PullQuery
    | GotPull ForgeNumber
    | GotDiff ForgeNumber
    | GotReadiness [ForgeNumber]
    | ListedReviews ForgeNumber
    | GotReview ForgeNumber ReviewId
    | ListedReviewComments ForgeNumber ReviewId
    | ListedUpdated UTCTime
    | ListedIssueComments ForgeNumber
    | GotTimeline ForgeNumber UTCTime
    | GotRelease Tag
    | ListedReleases
    | GotLatestRelease
    | GotTagCommit Tag
    | GotBranchCommit BranchName
    | CreatedReview ForgeNumber NewReview
    | SubmittedReview ForgeNumber ReviewId ReviewEvent
    | CreatedRelease NewRelease
    | UploadedAsset ReleaseId AssetName
    | DeletedAsset ReleaseId AssetId
    | EditedRelease ReleaseId ReleaseEdit
    | Downloaded Text
    | GotThread ForgeNumber
    | GotIssueComment CommentId
    | CreatedPull NewPull
    | EditedPullTitle ForgeNumber Text
    | CreatedComment ForgeNumber Text
    | RequestedReviews ForgeNumber [Login]
    | DismissedReview ForgeNumber ReviewId Text
    | ListedPackageVersions Owner PackageName
    | GotPackageVersion PackageName PackageVersion
    | AskedQuota
    | PutPackage PackageName PackageVersion Text
    | DeletedPackageVersion PackageName PackageVersion
    | MarkedReady ForgeNumber
    | DeletedRelease ReleaseId
    | DeletedTag Tag
    | DeletedBranch BranchName
    deriving stock (Eq, Show)


-- | A package version the fake registry holds: when it was made, and its
-- files' names and bytes.
data StoredVersion = StoredVersion
    { version :: PackageVersion
    , created :: UTCTime
    , stored :: [(Text, ByteString)]
    }
    deriving stock (Eq, Show)


-- | The state every fake shares: the world and the calls so far (newest
-- first).
type FakeForge es = (State World :> es, State [FakeCall] :> es)


-- | Run fakes over a world; returns the result, the world as the program
-- left it, and the calls in order.
runFake :: World -> Eff (State World : State [FakeCall] : es) a -> Eff es (a, World, [FakeCall])
runFake world program = do
    ((a, world'), calls) <- runState [] $ runState world program
    pure (a, world', reverse calls)


-- | Answer from the world; a 'MoveHeadAfterReads' quirk moves the head
-- once the pull request has been read that often. Readiness, as the real
-- interpreters: none on Forgejo and nothing asked for no numbers.
runPullsFake :: (FakeForge es) => Eff (Pulls : es) a -> Eff es a
runPullsFake = interpret_ $ \case
    GetPull repo number -> do
        result <- answer (GotPull number) $ \world ->
            case filter ((== number) . (.number)) (inRepo repo world) of
                pull : _ -> Right pull
                [] -> Left $ NotFound $ apiPath $ repoSegments repo <> ["pulls", numberText number]
        calls :: [FakeCall] <- get
        world :: World <- get
        let timesRead = length [() | GotPull n <- calls, n == number]
        sequence_
            [ modify $ \w -> w {pulls = Map.adjust (map $ moveHead number sha) repo w.pulls}
            | MoveHeadAfterReads after sha <- world.quirks
            , after == timesRead
            ]
        pure result
    ListPulls repo query -> answer (ListedPulls repo query) $ \world ->
        Right $ filter (matches query) $ inRepo repo world
    GetDiff repo number -> answer (GotDiff number) $ \world ->
        maybe (Left $ NotFound $ apiPath $ repoSegments repo <> ["pulls", numberText number <> ".diff"]) Right $
            Map.lookup (repo, number) world.diffs
    GetReadiness repo numbers -> do
        world :: World <- get
        case (world.forge, numbers) of
            (Forgejo, _) -> pure $ Right Nothing
            (GitHub, []) -> pure $ Right $ Just Map.empty
            (GitHub, _) -> answer (GotReadiness numbers) $ \w ->
                Right $ Just $ Map.fromList [(n, r) | n <- numbers, Just r <- [Map.lookup (repo, n) w.pullReadiness]]
  where
    inRepo repo world = Map.findWithDefault [] repo world.pulls
    matches query pull =
        stateMatches query.state pull.state
            && maybe True (== pull.author) query.poster
            && maybe True (\b -> headBranchName pull == Just b) query.headBranch
    -- The forge matches the head branch's name in any repository.
    headBranchName pull = case pull.head of
        FromBranch b -> Just b.branch
        HeadRepoGone b _ -> Just b
        FrozenImport _ -> Nothing
    stateMatches = \case
        OnlyOpen -> (== Open)
        OnlyClosed -> (/= Open)
        AnyState -> const True


-- | Answer from the world. A review that is not on the pull request is
-- 'NotFound', for itself and (but on GitHub, whose answer is the pull
-- request's comments filtered by review) for its comments.
runReviewsFake :: (FakeForge es) => Eff (Reviews : es) a -> Eff es a
runReviewsFake = interpret_ $ \case
    ListReviews repo number -> answer (ListedReviews number) $ \world ->
        Right $ Map.findWithDefault [] (repo, number) world.reviews
    GetReview repo number review -> answer (GotReview number review) $ \world ->
        case filter ((== review) . (.reviewId)) (Map.findWithDefault [] (repo, number) world.reviews) of
            found : _ -> Right found
            [] -> Left $ NotFound $ reviewPath repo number review []
    ListReviewComments repo number review -> answer (ListedReviewComments number review) $ \world ->
        if world.forge == GitHub || any ((== review) . (.reviewId)) (Map.findWithDefault [] (repo, number) world.reviews)
            then Right $ Map.findWithDefault [] (repo, number, review) world.reviewComments
            else Left $ NotFound $ reviewPath repo number review ["comments"]
  where
    reviewPath repo number review rest =
        apiPath $
            repoSegments repo
                <> ["pulls", numberText number, "reviews", T.pack $ show review.unReviewId]
                <> rest


-- | Write to the world as the forge does: a new pending review (or, as
-- Forgejo does, the comments added to our pending review if there is
-- one), and submitting a pending review with an event. The quirks make
-- what is stored differ from what was sent.
runReviewWritesFake :: (FakeForge es) => Eff (ReviewWrites : es) a -> Eff es a
runReviewWritesFake = interpret_ $ \case
    CreatePendingReview repo number new -> do
        modify (CreatedReview number new :)
        world :: World <- get
        case (writeFailure world, world.user) of
            (Just failure, _) -> pure $ Left failure
            (_, Left failure) -> pure $ Left failure
            (Nothing, Right me) -> do
                let existing = Map.findWithDefault [] (repo, number) world.reviews
                    ours = [r | r <- existing, r.reviewer == ByUser me, r.state == PendingReview]
                    rid = case ours of
                        r : _ -> r.reviewId
                        [] -> ReviewId $ 1 + maximum (99 : [i | r <- concat (Map.elems world.reviews), let ReviewId i = r.reviewId])
                    body = last $ new.body : [b | StoreBodyAs b <- world.quirks]
                    review =
                        Review
                            { reviewId = rid
                            , reviewer = ByUser me
                            , state = PendingReview
                            , commit = Just new.commit
                            , stale = False
                            , dismissed = False
                            , submittedAt = Nothing
                            , body
                            , codeComments = fromIntegral $ length new.comments
                            , url = "https://forge.test/review/" <> T.pack (show rid.unReviewId)
                            }
                    comments =
                        [ ReviewComment
                            { commentId = ReviewCommentId $ 1000 + fromIntegral i
                            , review = rid
                            , author = me
                            , body = c.body
                            , path = positionPath c.at
                            , line = shifted i $ case positionSide c.at of
                                NewSide -> OnNewLine $ positionLine c.at
                                OldSide -> OnOldLine $ positionLine c.at
                            , extraLines = positionExtraLines c.at
                            , createdAt = UTCTime (fromGregorian 2026 12 8) 0
                            , url = "https://forge.test/rc/" <> T.pack (show i)
                            }
                        | (i, c) <- zip [1 :: Int ..] new.comments
                        ]
                    shifted i line
                        | ShiftComment i `elem` world.quirks = case line of
                            OnNewLine l -> OnNewLine (l + 1)
                            OnOldLine l -> OnOldLine (l + 1)
                            OnFile -> OnFile
                            OnUnknownLine -> OnUnknownLine
                        | otherwise = line
                modify $ \w ->
                    w
                        { reviews = Map.insert (repo, number) (filter ((/= rid) . (.reviewId)) existing <> [review]) w.reviews
                        , reviewComments = Map.insertWith (flip (<>)) (repo, number, rid) comments w.reviewComments
                        }
                pure $ Right review
    SubmitReview repo number rid event body -> do
        modify (SubmittedReview number rid event :)
        world :: World <- get
        let existing = Map.findWithDefault [] (repo, number) world.reviews
        case (writeFailure world, filter ((== rid) . (.reviewId)) existing) of
            (Just failure, _) -> pure $ Left failure
            (_, [r])
                | r.state == PendingReview -> do
                    let submitted =
                            r
                                { state = last $ eventState event : [s | SubmitAs s <- world.quirks]
                                , body
                                , submittedAt = Just $ UTCTime (fromGregorian 2026 12 8) 3600
                                }
                    modify $ \w -> w {reviews = Map.insert (repo, number) (map (\x -> if x.reviewId == rid then submitted else x) existing) w.reviews}
                    pure $ Right submitted
                | otherwise -> pure $ Left $ Rejected (reviewsPath repo number rid) 422 "only a pending review can be submitted"
            _ -> pure $ Left $ NotFound $ reviewsPath repo number rid
  where
    writeFailure world = case world.blockedBy of
        Just b -> Just b
        Nothing -> listToMaybe [f | WritesFail f <- world.quirks]
    reviewsPath repo number rid =
        apiPath $ repoSegments repo <> ["pulls", numberText number, "reviews", T.pack $ show rid.unReviewId]


-- | Write pull requests as the forge does: an open one is refused (409)
-- when an open one from the same branch into the same base exists, and
-- needs the head owner's branch and the base branch. On Forgejo a draft
-- is sent as a prefixed title and read from the title; on GitHub it is a
-- flag, which only marking ready clears. An empty title edit is ignored,
-- as Forgejo ignores it.
runPullWritesFake :: (FakeForge es) => Eff (PullWrites : es) a -> Eff es a
runPullWritesFake = interpret_ $ \case
    CreatePull repo new -> fakeWrite (CreatedPull new) $ \world -> do
        me <- world.user
        let path = apiPath $ repoSegments repo <> ["pulls"]
            existing = Map.findWithDefault [] repo world.pulls
            heads = [(r, sha) | ((r, b), sha) <- Map.toList world.branches, r.owner.unOwner == new.headOwner.unLogin, b == new.headBranch]
        (fork, tip) <- case heads of
            h : _ -> Right h
            [] -> Left $ NotFound path
        case () of
            _
                | not $ Map.member (repo, new.base) world.branches -> Left $ NotFound path
                | any (sameHead fork) existing -> Left $ Rejected path 409 "pull request already exists for these targets"
                | otherwise -> do
                    let number = ForgeNumber $ 1 + maximum (99 : [n | p <- concat (Map.elems world.pulls), let ForgeNumber n = p.number])
                        title = keptTitle world $ Draft.storedTitle world.forge new.draft new.title
                        pull =
                            PullRequest
                                { number
                                , title
                                , body = new.body
                                , author = me
                                , state = Open
                                , draft = case world.forge of
                                    Forgejo -> readsAsDraft world title
                                    GitHub -> new.draft
                                , head = FromBranch BranchHead {repo = fork, branch = new.headBranch, sha = tip}
                                , headLabel = ""
                                , baseRef = new.base
                                , locked = False
                                , mergeable = MergesCleanly
                                , requestedReviewers = []
                                , labels = []
                                , url = "https://forge.test/pulls/" <> numberText number
                                }
                    Right (pull, world {pulls = Map.insert repo (existing <> [pull]) world.pulls})
      where
        sameHead fork p =
            p.state == Open && p.baseRef == new.base && case p.head of
                FromBranch b -> b.repo == fork && b.branch == new.headBranch
                _ -> False
    EditPullTitle repo number title -> fakeWrite (EditedPullTitle number title) $ \world ->
        withPull repo number [] world $ \pull ->
            let stored = keptTitle world title
                edited :: PullRequest
                edited
                    | T.null title = pull
                    | otherwise = case world.forge of
                        Forgejo -> pull {P.title = stored, P.draft = readsAsDraft world stored}
                        GitHub -> pull {P.title = stored}
             in Right (edited, replacePull repo edited world)
    MarkReady repo number -> fakeWrite (MarkedReady number) $ \world -> case world.forge of
        Forgejo -> Left $ Unsupported (HostId "fake") "Forgejo has no draft flag"
        GitHub ->
            withPull repo number [] world $ \pull ->
                let ready = pull {P.draft = False}
                 in Right (ready, replacePull repo ready world)
  where
    keptTitle world title = last $ title : [t | StorePullTitleAs t <- world.quirks]
    readsAsDraft world title = NoDraftPrefixes `notElem` world.quirks && hasDraftPrefix title


-- | Comment as the forge does: on a thread in the world (an issue or a
-- pull request); a locked one is refused (403) for us.
runCommentWritesFake :: (FakeForge es) => Eff (CommentWrites : es) a -> Eff es a
runCommentWritesFake = interpret_ $ \case
    CreateComment repo number body -> fakeWrite (CreatedComment number body) $ \world -> do
        me <- world.user
        let path = apiPath $ repoSegments repo <> ["issues", numberText number, "comments"]
        thread <- case filter ((== number) . (.number)) (Map.findWithDefault [] repo world.threads) of
            t : _ -> Right t
            [] -> Left $ NotFound path
        if thread.locked
            then Left $ Forbidden path "You cannot change a locked issue."
            else do
                let cid = CommentId $ 1 + maximum (500 : [i | c <- concat (Map.elems world.issueComments), let CommentId i = c.commentId])
                    comment =
                        IssueComment
                            { commentId = cid
                            , author = me
                            , body = last $ body : [b | StoreCommentBodyAs b <- world.quirks]
                            , createdAt = UTCTime (fromGregorian 2026 12 8) 7200
                            , url = "https://forge.test/ic/" <> T.pack (show cid.unCommentId)
                            }
                Right (comment, world {issueComments = Map.insertWith (flip (<>)) (repo, number) [comment] world.issueComments})


-- | Ask for and dismiss reviews as the forge does. A request validates
-- every user first (the author is refused, 422), then lists each as
-- requested and, on Forgejo, adds a request (a review) for each user
-- whose latest verdict is not one already. A dismissal takes an approval or change request on an open
-- pull request (403 otherwise).
runReviewerWritesFake :: (FakeForge es) => Eff (ReviewerWrites : es) a -> Eff es a
runReviewerWritesFake = interpret_ $ \case
    RequestReviewers repo number users -> fakeWrite (RequestedReviews number (toListNE users)) $ \world ->
        withPull repo number ["requested_reviewers"] world $ \pull -> do
            let path = apiPath $ repoSegments repo <> ["pulls", numberText number, "requested_reviewers"]
                existing = Map.findWithDefault [] (repo, number) world.reviews
                verdict u =
                    listToMaybe $
                        reverse
                            [ r
                            | r <- existing
                            , r.reviewer == ByUser u
                            , r.state `elem` [Approved, ChangesRequested, ReviewRequested]
                            ]
                fresh = [u | u <- toListNE users, fmap (.state) (verdict u) /= Just ReviewRequested]
                firstId = 1 + maximum (99 : [i | r <- concat (Map.elems world.reviews), let ReviewId i = r.reviewId])
                made =
                    [ Review
                        { reviewId = ReviewId i
                        , reviewer = ByUser u
                        , state = ReviewRequested
                        , commit = Nothing
                        , stale = False
                        , dismissed = False
                        , submittedAt = Nothing
                        , body = ""
                        , codeComments = 0
                        , url = "https://forge.test/review/" <> T.pack (show i)
                        }
                    | (i, u) <- zip [firstId ..] fresh
                    ]
                listed = pull {requestedReviewers = pull.requestedReviewers <> [u | u <- fresh, u `notElem` pull.requestedReviewers]}
            case () of
                _
                    | pull.author `elem` toListNE users -> Left $ Rejected path 422 "poster of pr can't be reviewer"
                    | RequestsIgnored `elem` world.quirks -> Right ((), world)
                    | world.forge == GitHub -> Right ((), replacePull repo listed world)
                    | otherwise ->
                        Right
                            ( ()
                            , (replacePull repo listed world)
                                { reviews = Map.insert (repo, number) (existing <> made) world.reviews
                                }
                            )
    DismissReview repo number rid message -> fakeWrite (DismissedReview number rid message) $ \world ->
        withPull repo number ["reviews", T.pack (show rid.unReviewId), "dismissals"] world $ \pull -> do
            let path = apiPath $ repoSegments repo <> ["pulls", numberText number, "reviews", T.pack (show rid.unReviewId), "dismissals"]
                existing = Map.findWithDefault [] (repo, number) world.reviews
            review <- case filter ((== rid) . (.reviewId)) existing of
                r : _ -> Right r
                [] -> Left $ NotFound path
            case () of
                _
                    | review.state `notElem` [Approved, ChangesRequested] || review.dismissed ->
                        Left $ Forbidden path "not need to dismiss this review because it's type is not Approve or change request"
                    | pull.state /= Open -> Left $ Forbidden path "not allow to dismiss a review on a closed pull request"
                    | DismissalsIgnored `elem` world.quirks -> Right (review, world)
                    | otherwise -> do
                        let dismissed = case world.forge of
                                Forgejo -> review {dismissed = True}
                                GitHub -> review {dismissed = True, state = DismissedVerdict}
                        Right
                            ( dismissed
                            , world {reviews = Map.insert (repo, number) (map (\r -> if r.reviewId == rid then dismissed else r) existing) world.reviews}
                            )
  where
    toListNE = foldr (:) []


-- | A write: logged, then failed by 'blockedBy', 'failOn' or a
-- 'WritesFail' quirk, or else applied to the world.
fakeWrite :: (FakeForge es) => FakeCall -> (World -> Either ApiFailure (a, World)) -> Eff es (Either ApiFailure a)
fakeWrite call change = do
    modify (call :)
    world :: World <- get
    case world.blockedBy <|> world.failOn call <|> listToMaybe [f | WritesFail f <- world.quirks] of
        Just failure -> pure $ Left failure
        Nothing -> case change world of
            Left failure -> pure $ Left failure
            Right (a, world') -> do
                modify (const world')
                pure $ Right a


-- | A pull request of the world, or 'NotFound' at the path of the write
-- asking for it (the pull request's path and the rest).
withPull :: RepoRef -> ForgeNumber -> [Text] -> World -> (PullRequest -> Either ApiFailure b) -> Either ApiFailure b
withPull repo number rest world k = case filter ((== number) . (.number)) (Map.findWithDefault [] repo world.pulls) of
    pull : _ -> k pull
    [] -> Left $ NotFound $ apiPath $ repoSegments repo <> ["pulls", numberText number] <> rest


-- | The world with a pull request replaced by its new version.
replacePull :: RepoRef -> PullRequest -> World -> World
replacePull repo pull world =
    world {pulls = Map.adjust (map $ \p -> if p.number == pull.number then pull else p) repo world.pulls}


-- | A pull request's head moved to a commit.
moveHead :: ForgeNumber -> Sha -> PullRequest -> PullRequest
moveHead number sha pull
    | pull.number /= number = pull
    | otherwise = case pull.head of
        FromBranch b -> pull {head = FromBranch b {sha}}
        FrozenImport _ -> pull {head = FrozenImport sha}
        HeadRepoGone branch _ -> pull {head = HeadRepoGone branch sha}


-- | Answer from the world: one thread, threads updated at or after the
-- time, a thread's comments, one comment by id.
runIssuesFake :: (FakeForge es) => Eff (Issues : es) a -> Eff es a
runIssuesFake = interpret_ $ \case
    GetThread repo number -> answer (GotThread number) $ \world ->
        case filter ((== number) . (.number)) (Map.findWithDefault [] repo world.threads) of
            t : _ -> Right t
            [] -> Left $ NotFound $ apiPath $ repoSegments repo <> ["issues", numberText number]
    GetIssueComment repo cid -> answer (GotIssueComment cid) $ \world ->
        case [c | ((r, _), cs) <- Map.toList world.issueComments, r == repo, c <- cs, c.commentId == cid] of
            c : _ -> Right c
            [] -> Left $ NotFound $ apiPath $ repoSegments repo <> ["issues", "comments", T.pack $ show cid.unCommentId]
    ListUpdatedSince repo since -> answer (ListedUpdated since) $ \world ->
        Right $ filter ((>= since) . (.updatedAt)) $ Map.findWithDefault [] repo world.threads
    ListIssueComments repo number -> answer (ListedIssueComments number) $ \world ->
        Right $ Map.findWithDefault [] (repo, number) world.issueComments


-- | Answer from the world: entries made at or after the time.
runTimelineFake :: (FakeForge es) => Eff (Timeline : es) a -> Eff es a
runTimelineFake = interpret_ $ \case
    GetTimeline repo number since -> answer (GotTimeline number since) $ \world ->
        Right $ filter ((>= since) . (.at)) $ Map.findWithDefault [] (repo, number) world.timelines


-- | Answer from the world. The Latest release is the newest (highest id)
-- published, stable one.
runReleasesFake :: (FakeForge es) => Eff (Releases : es) a -> Eff es a
runReleasesFake = interpret_ $ \case
    GetReleaseByTag repo tag -> answer (GotRelease tag) $ \world ->
        case filter ((== tag) . (.tag)) (inRepo repo world) of
            release : _ -> Right release
            [] -> Left $ NotFound $ apiPath $ repoSegments repo <> ["releases", "tags", tag.unTag]
    ListReleases repo -> answer ListedReleases $ Right . inRepo repo
    GetLatestRelease repo -> answer GotLatestRelease $ \world ->
        case reverse [r | r <- inRepo repo world, r.publication == Published, r.channel == Stable] of
            newest : _ -> Right newest
            [] -> Left $ NotFound $ apiPath $ repoSegments repo <> ["releases", "latest"]
  where
    inRepo repo world = Map.findWithDefault [] repo world.releases


-- | Answer from the world's tags and branches.
runRefsFake :: (FakeForge es) => Eff (Refs : es) a -> Eff es a
runRefsFake = interpret_ $ \case
    GetTagCommit repo tag -> answer (GotTagCommit tag) $ \world ->
        maybe (Left $ NotFound $ apiPath $ repoSegments repo <> ["tags", tag.unTag]) Right $
            Map.lookup (repo, tag) world.tags
    GetBranchCommit repo branch -> answer (GotBranchCommit branch) $ \world ->
        maybe (Left $ NotFound $ apiPath $ repoSegments repo <> ["branches", branch.unBranchName]) Right $
            Map.lookup (repo, branch) world.branches


-- | Write releases as the forge does: a create makes the tag at the
-- branch's tip (refused for a tag that has a release, or a branch that
-- is not there); an upload serves the local file's bytes at the asset's
-- URL; a delete removes the asset; an edit replaces title and body.
runReleaseWritesFake :: (FakeForge es) => Eff (ReleaseWrites : es) a -> Eff es a
runReleaseWritesFake = interpret_ $ \case
    CreateRelease repo new -> write (CreatedRelease new) $ \world -> do
        let existing = Map.findWithDefault [] repo world.releases
            path = apiPath $ repoSegments repo <> ["releases"]
        case Map.lookup (repo, new.target) world.branches of
            _ | any ((== new.tag) . (.tag)) existing -> Left $ Rejected path 409 "release already exists"
            Nothing -> Left $ Rejected path 422 "target branch does not exist"
            Just tip -> do
                let release =
                        Release
                            { releaseId = ReleaseId $ 1 + maximum (6 : [i | r <- concat (Map.elems world.releases), let ReleaseId i = r.releaseId])
                            , tag = new.tag
                            , target = new.target.unBranchName
                            , title = new.title
                            , body = storedBody world new.body
                            , author = fromRight (Login "nobody") world.user
                            , publication = Published
                            , channel = new.channel
                            , assets = []
                            }
                Right
                    ( release
                    , world
                        { releases = Map.insert repo (existing <> [release]) world.releases
                        , tags = Map.insertWith (\_ old -> old) (repo, new.tag) tip world.tags
                        }
                    )
    UploadAsset repo rid name file -> write (UploadedAsset rid name) $ \world ->
        withRelease repo rid world $ \release -> case Map.lookup file world.files of
            Nothing -> Left $ Rejected (assetsPath repo rid) 400 "no file"
            Just bytes -> do
                let asset =
                        Asset
                            { assetId = AssetId $ 1 + maximum (0 : [i | r <- concat (Map.elems world.releases), a <- r.assets, let AssetId i = a.assetId])
                            , name
                            , size = fromIntegral $ BS.length bytes
                            , download = assetUrl repo release.tag name
                            }
                    served = bytes <> BS.concat [extra | CorruptUploads extra <- world.quirks]
                Right
                    ( asset
                    , (replaceRelease repo release {assets = release.assets <> [asset]} world)
                        { downloads = Map.insert asset.download served world.downloads
                        }
                    )
    DeleteAsset repo rid aid -> write (DeletedAsset rid aid) $ \world ->
        withRelease repo rid world $ \release ->
            if any ((== aid) . (.assetId)) release.assets
                then Right ((), replaceRelease repo release {assets = filter ((/= aid) . (.assetId)) release.assets} world)
                else Left $ NotFound $ apiPath $ repoSegments repo <> ["releases", idText rid, "assets", T.pack $ show aid.unAssetId]
    DeleteRelease repo rid -> write (DeletedRelease rid) $ \world ->
        withRelease repo rid world $ \release ->
            Right
                ( ()
                , world
                    { releases = Map.adjust (filter ((/= rid) . (.releaseId))) repo world.releases
                    , downloads = foldr (Map.delete . (.download)) world.downloads release.assets
                    }
                )
    EditRelease repo rid edit -> write (EditedRelease rid edit) $ \world ->
        withRelease repo rid world $ \release ->
            let Release {releaseId, tag, target, author, publication, channel, assets} = release
                edited = Release {releaseId, tag, target, title = edit.title, body = storedBody world edit.body, author, publication, channel, assets}
             in Right (edited, replaceRelease repo edited world)
  where
    write call change = do
        modify (call :)
        world :: World <- get
        case world.blockedBy <|> world.failOn call of
            Just failure -> pure $ Left failure
            Nothing -> case change world of
                Left failure -> pure $ Left failure
                Right (a, world') -> do
                    modify (const world')
                    pure $ Right a
    storedBody world body = last $ body : [b | StoreReleaseBodyAs b <- world.quirks]
    withRelease repo rid world k = case filter ((== rid) . (.releaseId)) (Map.findWithDefault [] repo world.releases) of
        release : _ -> k release
        [] -> Left $ NotFound $ apiPath $ repoSegments repo <> ["releases", idText rid]
    replaceRelease repo release world =
        world {releases = Map.adjust (map $ \r -> if r.releaseId == release.releaseId then release else r) repo world.releases}
    assetsPath repo rid = apiPath $ repoSegments repo <> ["releases", idText rid, "assets"]
    idText rid = T.pack $ show rid.unReleaseId


-- | Delete the world's tags and branches; one that is not there is
-- 'NotFound' (GitHub answers 422 there; either way nothing is deleted).
runRefWritesFake :: (FakeForge es) => Eff (RefWrites : es) a -> Eff es a
runRefWritesFake = interpret_ $ \case
    DeleteTag repo tag -> fakeWrite (DeletedTag tag) $ \world ->
        if Map.member (repo, tag) world.tags
            then Right ((), world {tags = Map.delete (repo, tag) world.tags})
            else Left $ NotFound $ apiPath $ repoSegments repo <> ["tags", tag.unTag]
    DeleteBranch repo branch -> fakeWrite (DeletedBranch branch) $ \world ->
        if Map.member (repo, branch) world.branches
            then Right ((), world {branches = Map.delete (repo, branch) world.branches})
            else Left $ NotFound $ apiPath $ repoSegments repo <> ["branches", branch.unBranchName]


-- | Answer from the world's registry, as the forge does: an owner's
-- versions of one generic package (newest first), one version, the quota.
runPackagesFake :: (FakeForge es) => Eff (Packages : es) a -> Eff es a
runPackagesFake = interpret_ $ \case
    ListPackageVersions owner name -> answer (ListedPackageVersions owner name) $ \world ->
        Right [entry name v | v <- Map.findWithDefault [] (owner, name) world.packages]
    GetPackageVersion owner name version -> answer (GotPackageVersion name version) $ \world ->
        case [v | v <- Map.findWithDefault [] (owner, name) world.packages, v.version == version] of
            v : _ -> Right $ entry name v
            [] -> Left $ NotFound $ apiPath ["packages", owner.unOwner, "generic", name.unPackageName, version.unPackageVersion]
    GetQuota -> answer AskedQuota (.quota)
  where
    entry name v = PackageEntry {name, version = v.version, created = v.created}


-- | Write the world's registry as the forge does: an upload makes the
-- version (newest first) or adds a file to it, refuses a file already
-- there (409), and serves the bytes at the file's download URL
-- ('CorruptUploads' adds to them); a delete takes the version and its
-- downloads.
runPackageWritesFake :: (FakeForge es) => Eff (PackageWrites : es) a -> Eff es a
runPackageWritesFake = interpret_ $ \case
    PutPackageFile owner name version file path -> do
        modify (PutPackage name version file :)
        world :: World <- get
        let existing = Map.findWithDefault [] (owner, name) world.packages
            filePath' = packagesPath [owner.unOwner, "generic", name.unPackageName, version.unPackageVersion, file]
        case (world.blockedBy <|> world.failOn (PutPackage name version file), Map.lookup path world.files) of
            (Just failure, _) -> pure $ Left failure
            (_, Nothing) -> pure $ Left $ Rejected filePath' 400 "no file"
            (_, Just bytes)
                | any (\v -> v.version == version && any ((== file) . fst) v.stored) existing ->
                    pure $ Left $ Rejected filePath' 409 "package file already exists"
                | otherwise -> do
                    let served = bytes <> BS.concat [extra | CorruptUploads extra <- world.quirks]
                        versions
                            | any ((== version) . (.version)) existing =
                                [ if w.version == version then StoredVersion {version, created = w.created, stored = w.stored <> [(file, bytes)]} else w
                                | w <- existing
                                ]
                            | otherwise = StoredVersion {version, created = UTCTime (fromGregorian 2026 12 10) 0, stored = [(file, bytes)]} : existing
                    modify $ \w ->
                        w
                            { packages = Map.insert (owner, name) versions w.packages
                            , downloads = Map.insert (packageFileUrl fakeBase owner name version file) served w.downloads
                            }
                    pure $ Right ()
    DeletePackageVersion owner name version -> do
        modify (DeletedPackageVersion name version :)
        world :: World <- get
        let existing = Map.findWithDefault [] (owner, name) world.packages
        case world.blockedBy <|> world.failOn (DeletedPackageVersion name version) of
            Just failure -> pure $ Left failure
            Nothing -> case [v | v <- existing, v.version == version] of
                [] -> pure $ Left $ NotFound $ apiPath ["packages", owner.unOwner, "generic", name.unPackageName, version.unPackageVersion]
                v : _ -> do
                    modify $ \w ->
                        w
                            { packages = Map.insert (owner, name) [x | x <- existing, x.version /= version] w.packages
                            , downloads = foldr (Map.delete . packageFileUrl fakeBase owner name version . fst) w.downloads v.stored
                            }
                    pure $ Right ()


-- | The fake forge's address.
fakeBase :: BaseUrl
fakeBase = either (error . T.unpack) id $ mkBaseUrl "https://forge.test"


-- | Where the fake forge serves a release's asset.
assetUrl :: RepoRef -> Tag -> AssetName -> Text
assetUrl repo tag name = "https://forge.test/" <> renderRepoRef repo <> "/releases/download/" <> tag.unTag <> "/" <> name.unAssetName


-- | Serve the world's downloads; a URL in 'failDownloads' fails so, one
-- not in 'downloads' answers 404. Each download is logged.
runDownloadsFake :: (FakeForge es) => Eff (Downloads : es) a -> Eff es a
runDownloadsFake = interpret_ $ \case
    FetchBytes url limit ->
        served url $ \bytes _ ->
            if fromIntegral (BS.length bytes) > limit
                then Left $ DownloadUnkept (renderDownloadUrl url) "over the limit"
                else Right bytes
    DownloadToFile url path -> do
        result <- served url $ \bytes world ->
            if Set.member (dirOf path) world.dirs
                then Right bytes
                else Left $ DownloadUnkept (renderDownloadUrl url) "no such folder"
        case result of
            Left failure -> pure $ Left failure
            Right bytes -> do
                modify $ \w -> w {files = Map.insert path bytes w.files}
                pure $ Right ()
    HashDownload url -> served url $ \bytes _ -> Right $ sha256Strict bytes
  where
    served url use = do
        let key = renderDownloadUrl url
        modify (Downloaded key :)
        world :: World <- get
        case (Map.lookup key world.failDownloads, Map.lookup key world.downloads) of
            (Just failure, _) -> pure $ Left failure
            (_, Nothing) -> pure $ Left $ DownloadStatus key 404
            (_, Just bytes) -> pure $ use bytes world


-- | The parent folder of a path.
dirOf :: FilePath -> FilePath
dirOf = reverse . drop 1 . dropWhile (/= '/') . reverse


-- | The world's local disk.
runFilesFake :: (FakeForge es) => Eff (Files : es) a -> Eff es a
runFilesFake = interpret_ $ \case
    HashFile path -> withFile path $ Right . sha256Strict
    FileSize path -> withFile path $ Right . fromIntegral . BS.length
    PathExists path -> do
        world :: World <- get
        pure $ Map.member path world.files || Set.member path world.dirs
    MoveFile from to -> do
        world :: World <- get
        case Map.lookup from world.files of
            Nothing -> pure $ Left $ FileFailure from Missing
            Just bytes -> do
                modify $ \w -> w {files = Map.insert to bytes $ Map.delete from w.files}
                pure $ Right ()
    RemoveFile path -> modify $ \w -> w {files = Map.delete path w.files}
    ReadBytes path -> withFile path Right
    FoldLines path step start -> withFile path $ Right . foldl' step start . BC.lines
    WriteBytes path bytes _ -> do
        modify $ \w -> w {files = Map.insert path bytes w.files}
        pure $ Right ()
    CopyFileTo from to -> do
        world :: World <- get
        case Map.lookup from world.files of
            Nothing -> pure $ Left $ FileFailure from Missing
            Just bytes -> do
                modify $ \w -> w {files = Map.insert to bytes w.files}
                pure $ Right ()
    ListFiles dir -> do
        world :: World <- get
        pure $ Right [drop (length dir + 1) path | path <- Map.keys world.files, (dir <> "/") `isPrefixOf` path]
    MakeDirectory dir -> do
        modify $ \w -> w {dirs = Set.insert dir w.dirs}
        pure $ Right ()
    RemoveTree dir ->
        modify $ \w ->
            w
                { files = Map.filterWithKey (\path _ -> not ((dir <> "/") `isPrefixOf` path)) w.files
                , dirs = Set.filter (\d -> d /= dir && not ((dir <> "/") `isPrefixOf` d)) w.dirs
                }
  where
    withFile path use = do
        world :: World <- get
        pure $ maybe (Left $ FileFailure path Missing) use $ Map.lookup path world.files


-- | Answer from the world.
runServerFake :: (FakeForge es) => Eff (Server : es) a -> Eff es a
runServerFake = interpret_ $ \case
    GetServerVersion -> answer AskedVersion (.version)
    GetCurrentUser -> answer AskedUser (.user)


-- | Answer from the world's remote heads and its local history; a commit
-- the history lacks fails as git does (exit 128).
runGitFake :: (State World :> es) => Eff (Git : es) a -> Eff es a
runGitFake = interpret_ $ \case
    RemoteHead url -> do
        world :: World <- get
        pure $ case Map.lookup url world.remoteHeads of
            Just sha -> Right sha
            Nothing -> Left $ GitFailed 128 $ "fatal: repository '" <> url <> "' not found"
    IsAncestor _ older newer -> do
        world :: World <- get
        pure $ do
            _ <- known world older
            _ <- known world newer
            Right $ older `elem` ancestry world newer
    SameTreeOutside _ a b _ -> do
        world :: World <- get
        pure $ (==) . snd <$> known world a <*> (snd <$> known world b)
  where
    known world sha = maybe (Left $ GitFailed 128 "fatal: Not a valid commit name") Right $ Map.lookup sha world.commits
    ancestry world sha = sha : concatMap (ancestry world) (maybe [] fst $ Map.lookup sha world.commits)


-- | Keep every event, in order, and return them with the result.
runLogCollect :: Eff (Log : es) a -> Eff es (a, [LogEvent])
runLogCollect =
    fmap (fmap reverse) . reinterpret_ (runState []) (\(Emit event) -> modify (event :))


-- | Log the call, then answer from the world unless it is blocked or
-- that call fails.
answer :: (FakeForge es) => FakeCall -> (World -> Either ApiFailure a) -> Eff es (Either ApiFailure a)
answer call reply = do
    modify (call :)
    world :: World <- get
    pure $ maybe (maybe (reply world) Left $ world.failOn call) Left world.blockedBy


numberText :: ForgeNumber -> Text
numberText = T.pack . show . (.unForgeNumber)
