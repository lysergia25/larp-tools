{- | The commands that check: @doctor@ (the setup, on one host or all)
and @watch@ (what is new on our pull requests and watched threads).
-}
module LarpTools.Cli.Check
    ( doctor
    , watch
    ) where

import System.Console.CmdArgs.Explicit (flagBool)

import LarpTools.Cli.Internal.Node (Node, Spec (..), leaf)
import LarpTools.Cli.Internal.Value (filePath, forgeNumber, positional, seconds, time, valued)
import LarpTools.Cli.Types (Command (..), Common (..), DoctorScope (..), WatchOptions (..))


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


-- | @watch@: what is new on our pull requests and the watched threads.
watch :: Node
watch =
    leaf
        Spec
            { name = "watch"
            , help = "Print what is new on our pull requests, the watchlist's threads and N...: comments, reviews, pushes, state changes, a head past our review, conflicts"
            , start = WatchOptions {waitSeconds = Nothing, watchlistFile = Nothing, sinceTime = Nothing, extra = []}
            , flags =
                [ valued ["wait"] "SECS" "Check every SECS seconds until there is news, then print it and exit" seconds $
                    \v o -> o {waitSeconds = Just v}
                , valued ["watchlist"] "FILE" "Others' threads to follow: a number first on each line, then a note" filePath $
                    \v o -> o {watchlistFile = Just v}
                , valued ["since", "s"] "TIME" "Look back to this ISO 8601 time instead of the last check" time $
                    \v o -> o {sinceTime = Just v}
                ]
            , args = ([], Just $ positional "[N]" "a thread number above 0" forgeNumber $ \v o -> o {extra = o.extra <> [v]})
            , finish = \_ -> Right . Watch
            }
