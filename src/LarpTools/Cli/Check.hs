{- | The commands that check: @doctor@ (the setup, on one host or all)
and @watch@ (what is new on our pull requests and watched threads).
-}
module LarpTools.Cli.Check
    ( doctor
    , watch
    ) where

import Data.Maybe (fromMaybe)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)
import System.Console.CmdArgs.Explicit (flagBool)

import LarpTools.Cli.Internal.Node (Node, Spec (..), leaf)
import LarpTools.Cli.Internal.Value (filePath, forgeNumber, positional, seconds, time, valued, wake)
import LarpTools.Cli.Types (Command (..), Common (..), DoctorScope (..), WatchOptions (..), WatchWait (WatchWait))
import LarpTools.Forge.Types (ForgeNumber)
import LarpTools.Watch.Wake (Wake, defaultWake)


-- | @doctor@: the checks on one host or all.
doctor :: Node
doctor =
    leaf
        Spec
            { name = "doctor"
            , help = "Check the config, the token, git and the API; report a Cloudflare challenge"
            , start = SelectedHost
            , flags = [flagBool ["all-hosts", "a"] (\on _ -> if on then AllHosts else SelectedHost) "Check every configured host, not only one"]
            , args = ([], Nothing)
            , finish = \shared scope -> case (scope, shared.selectedHost) of
                (AllHosts, Just _) -> Left "give --host or --all-hosts, not both"
                _ -> Right $ Doctor scope
            }


-- | @watch@ on its way: the wait's two flags come apart on the command
-- line, and @--wake@ means nothing without @--wait@.
data WatchDraft = WatchDraft
    { draftWait :: Maybe Natural
    , draftWake :: Maybe Wake
    , draftWatchlist :: Maybe FilePath
    , draftSince :: Maybe UTCTime
    , draftExtra :: [ForgeNumber]
    }


-- | @watch@: what is new on our pull requests and the watched threads.
watch :: Node
watch =
    leaf
        Spec
            { name = "watch"
            , help = "Print what is new on our pull requests, the watchlist's threads and N...: comments, reviews, pushes, state changes, a head past our review, conflicts"
            , start = WatchDraft {draftWait = Nothing, draftWake = Nothing, draftWatchlist = Nothing, draftSince = Nothing, draftExtra = []}
            , flags =
                [ valued ["wait"] "SECS" "Check every SECS seconds until there is news, then print it and exit" seconds $
                    \v d -> d {draftWait = Just v}
                , valued
                    ["wake"]
                    "decisions|ours|all"
                    "With --wait, which news ends it: decisions (the default) is a change in our pull requests' merge readiness (GitHub's review decision or merge state; on Forgejo, as ours), a close, merge or reopen of ours by someone else, or a new conflict; ours is anything on our pull requests; all is any news. On others' threads all but all wait for a close, merge, reopen or a head past our review, and our own pushes, closes, merges and reopens never end a wait. The rest waits for the report that ends the wait"
                    wake
                    $ \v d -> d {draftWake = Just v}
                , valued ["watchlist"] "FILE" "Others' threads to follow: a number first on each line, then a note" filePath $
                    \v d -> d {draftWatchlist = Just v}
                , valued ["since", "s"] "TIME" "Look back to this ISO 8601 time instead of the last check" time $
                    \v d -> d {draftSince = Just v}
                ]
            , args = ([], Just $ positional "[N]" "a thread number above 0" forgeNumber $ \v d -> d {draftExtra = d.draftExtra <> [v]})
            , finish = \_ d -> do
                wait <- case (d.draftWait, d.draftWake) of
                    (Nothing, Just _) -> Left "--wake chooses what ends --wait: give --wait SECS too, or drop --wake"
                    (Nothing, Nothing) -> Right Nothing
                    (Just secs, w) -> Right $ Just $ WatchWait secs $ fromMaybe defaultWake w
                pure $ Watch WatchOptions {wait, watchlistFile = d.draftWatchlist, sinceTime = d.draftSince, extra = d.draftExtra}
            }
