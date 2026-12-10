{- | The client boundary for failures below HTTP: http-client's and req's
exceptions, as the network library raises them, read into the closed
'TransportProblem', with the host named and no library text kept.
-}
module LarpTools.Forge.Http.TransportTest
    ( tests
    ) where

import Control.Exception (toException)
import GHC.IO.Exception (IOErrorType (..), IOException (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Network.HTTP.Client qualified as Http
import Network.HTTP.Req qualified as Req

import LarpTools.Assert (assertContains, assertNotContains)
import LarpTools.Forge.Http.Transport (transportOf, transportOfHttp)
import LarpTools.Forge.Transport (Transport (..), TransportProblem (..), describeTransport, transientTransport)


tests :: TestTree
tests =
    testGroup
        "Transport"
        [ testCase "a DNS failure, a refusal, no route and timeouts are each named" $ do
            request <- Http.parseRequest "https://forge.example/api/v1/user"
            let failing = transportOfHttp "fallback" . Http.HttpExceptionRequest request
                connect = failing . Http.ConnectionFailure . toException
            connect (ioError' NoSuchThing dnsLocation "Name or service not known")
                @?= Transport "forge.example" (NameNotResolved "Name or service not known")
            connect (ioError' NoSuchThing "Network.Socket.connect: <socket: 11>" "Connection refused")
                @?= Transport "forge.example" ConnectionRefused
            connect (ioError' NoSuchThing "Network.Socket.connect: <socket: 11>" "Network is unreachable")
                @?= Transport "forge.example" NoRoute
            connect (ioError' OtherError "Network.Socket.connect: <socket: 11>" "Something odd")
                @?= Transport "forge.example" (OtherTransport "Something odd")
            failing Http.ConnectionTimeout @?= Transport "forge.example" ConnectTimedOut
            failing Http.ResponseTimeout @?= Transport "forge.example" ResponseTimedOut
            failing Http.NoResponseDataReceived @?= Transport "forge.example" ConnectionClosed
        , testCase "the host keeps a port that is not the scheme's own; req's wrapper is read through" $ do
            plain <- Http.parseRequest "http://127.0.0.1:9/x"
            secure <- Http.parseRequest "https://forge.example:8443/x"
            let hostOf = (.host)
            hostOf (transportOfHttp "f" (Http.HttpExceptionRequest plain Http.ConnectionTimeout)) @?= "127.0.0.1:9"
            hostOf (transportOf "f" (Req.VanillaHttpException (Http.HttpExceptionRequest secure Http.ConnectionTimeout)))
                @?= "forge.example:8443"
            hostOf (transportOfHttp "fallback" (Http.InvalidUrlException "x" "no scheme")) @?= "fallback"
        , testCase "the message says what, where, why and what to do, and nothing of the library's" $ do
            let dns = describeTransport $ Transport "larp.example" $ NameNotResolved "Name or service not known"
            assertContains "cannot reach larp.example: the name does not resolve (DNS" dns
            assertContains "check the host's url in the config, or retry later" dns
            mapM_ (assertNotContains "getAddrInfo") [dns]
            assertContains "nothing listens" $ describeTransport $ Transport "h" ConnectionRefused
            assertContains "check this machine's network" $ describeTransport $ Transport "h" NoRoute
        , testCase "every problem but a failed TLS handshake may pass with time" $ do
            map transientTransport [NameNotResolved "x", ConnectionRefused, NoRoute, ConnectTimedOut, ResponseTimedOut, ConnectionClosed, OtherTransport "x"]
                @?= replicate 7 True
            transientTransport TlsFailed @?= False
        ]


-- | An IO error as the network library raises one: its type, where it
-- arose, and the system's description.
ioError' :: IOErrorType -> String -> String -> IOException
ioError' kind location description =
    IOError
        { ioe_handle = Nothing
        , ioe_type = kind
        , ioe_location = location
        , ioe_description = description
        , ioe_errno = Nothing
        , ioe_filename = Nothing
        }


-- | Where the resolver's failure arises (as network 3 words it).
dnsLocation :: String
dnsLocation = "Network.Socket.getAddrInfo (called with preferred socket type/protocol: AddrInfo {}, host name: Just \"forge.example\", service name: Just \"443\")"
