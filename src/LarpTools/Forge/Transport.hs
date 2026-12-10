{- | Why a request got no reply at all: the connection to the host failed
below HTTP. One closed type, read from the HTTP library's exception at the
client boundary ("LarpTools.Forge.Http.Transport"), and one message for
a person or an agent: what failed, where, why, and what to do next.
-}
module LarpTools.Forge.Transport
    ( Transport (..)
    , TransportProblem (..)
    , describeTransport
    , transientTransport
    ) where

import Data.Text (Text)


-- | The host a request went to (@name@ or @name:port@), and what went
-- wrong on the way.
data Transport = Transport
    { host :: Text
    , problem :: TransportProblem
    }
    deriving stock (Eq, Show)


-- | What went wrong below HTTP.
data TransportProblem
    = -- | DNS has no address for the name; the resolver's reason.
      NameNotResolved Text
    | -- | Nothing listens at the host's port.
      ConnectionRefused
    | -- | No route to the host: this machine's network is down, or the
      -- address is unreachable from it.
      NoRoute
    | -- | Connecting took too long.
      ConnectTimedOut
    | -- | Connected, but no answer came in time.
      ResponseTimedOut
    | -- | The host closed the connection without an answer.
      ConnectionClosed
    | -- | The TLS handshake failed.
      TlsFailed
    | -- | Another failure below HTTP; the system's short reason.
      OtherTransport Text
    deriving stock (Eq, Show)


-- | One line: what, where, why, and the next step.
describeTransport :: Transport -> Text
describeTransport t = "cannot reach " <> t.host <> ": " <> why t.problem
  where
    why = \case
        NameNotResolved reason ->
            "the name does not resolve (DNS: "
                <> reason
                <> "); check the host's url in the config, or retry later (a DNS outage passes)"
        ConnectionRefused ->
            "the connection was refused (nothing listens at that port); check the host's url in the config, or retry when the forge is back up"
        NoRoute -> "there is no route to it; check this machine's network, then retry"
        ConnectTimedOut -> "connecting timed out; check this machine's network, or retry later"
        ResponseTimedOut -> "it took the request but did not answer in time; retry later"
        ConnectionClosed -> "it closed the connection without answering; retry later"
        TlsFailed -> "the TLS handshake failed; check that the host's url is right and serves https, or retry later"
        OtherTransport reason -> "the connection failed (" <> reason <> "); retry later"


-- | Whether waiting may cure it: every problem but a failed TLS
-- handshake, which a retry meets again.
transientTransport :: TransportProblem -> Bool
transientTransport = \case
    TlsFailed -> False
    _ -> True
