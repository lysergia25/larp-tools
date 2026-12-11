{-# LANGUAGE TypeFamilies #-}

{- | What the tool reports about its own requests, as typed events. An event
holds paths, counts and durations only, never a header or a token, so
logging cannot leak a secret. The real interpreter writes events to
stderr behind @--verbose@; tests collect them.
-}
module LarpTools.Log
    ( Log (..)
    , LogEvent (..)
    , logEvent
    , Verbosity (..)
    , runLogStderr
    , renderLogEvent
    ) where

import Control.Monad (when)
import Data.Text (Text)
import Data.Time (NominalDiffTime)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)
import System.IO (stderr)

import Data.Text qualified as T
import Data.Text.IO qualified as T

import LarpTools.Forge.Types (ApiPath, HttpMethod (..), renderApiPath)


-- | The logging effect.
data Log :: Effect where
    Emit :: LogEvent -> Log m ()


type instance DispatchOf Log = Dynamic


-- | Something the tool did that a person debugging it may want to see.
data LogEvent
    = -- | A request is about to go out.
      RequestSent HttpMethod ApiPath
    | -- | A page of a listing arrived: its number and its entry count.
      PageFetched ApiPath Int Int
    | -- | @null@ entries the forge put in a listing, skipped.
      NullsSkipped ApiPath Int
    | -- | The tool waited this long to keep its distance from the host.
      Spaced NominalDiffTime
    | -- | A request was retried this many times before its final answer.
      Retried ApiPath Int
    | -- | A read hit GitHub's rate limit and waits this long to try again.
      RateLimitWait ApiPath NominalDiffTime
    | -- | A download (no token) is about to go out, to this URL: the
      -- asset's public address, or where its host redirected.
      DownloadSent Text
    deriving stock (Eq, Show)


-- | Record an event.
logEvent :: (Log :> es) => LogEvent -> Eff es ()
logEvent = send . Emit


-- | Whether events are shown.
data Verbosity
    = Quiet
    | Verbose
    deriving stock (Eq, Show)


-- | Write events to stderr, one line each, when 'Verbose'.
runLogStderr :: (IOE :> es) => Verbosity -> Eff (Log : es) a -> Eff es a
runLogStderr verbosity = interpret_ $ \case
    Emit event -> when (verbosity == Verbose) $ liftIO $ T.hPutStrLn stderr $ renderLogEvent event


-- | One line, prefixed with @larp-tools:@.
renderLogEvent :: LogEvent -> Text
renderLogEvent =
    ("larp-tools: " <>) . \case
        RequestSent method path -> methodName method <> " " <> renderApiPath path
        PageFetched path page count ->
            renderApiPath path <> ": page " <> tshow page <> ", " <> tshow count <> " entries"
        NullsSkipped path count -> renderApiPath path <> ": skipped " <> tshow count <> " null entries"
        Spaced wait -> "waited " <> tshow wait <> " between requests"
        Retried path count -> renderApiPath path <> ": retried " <> tshow count <> " times"
        RateLimitWait path wait -> renderApiPath path <> ": rate limited; waiting " <> tshow wait <> " to try again"
        DownloadSent url -> "download " <> url
  where
    methodName = \case
        HttpGet -> "GET"
        HttpPost -> "POST"
        HttpPatch -> "PATCH"
        HttpDelete -> "DELETE"
        HttpPut -> "PUT"
    tshow :: (Show a) => a -> Text
    tshow = T.pack . show
