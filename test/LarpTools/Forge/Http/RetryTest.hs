{- | The retry judges, tested directly: reads retry on gateway errors and
broken connections; writes never do, and neither does a challenge.
-}
module LarpTools.Forge.Http.RetryTest
    ( tests
    ) where

import Control.Exception (toException)
import Network.HTTP.Types (methodDelete, methodGet, methodPatch, methodPost, methodPut)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Network.HTTP.Client qualified as Http
import Network.HTTP.Req qualified as Req

import LarpTools.Forge.Http.Retry (retryException, retryReply)


tests :: TestTree
tests =
    testGroup
        "Retry"
        [ testCase "a GET is retried on 502, 503 and 504 (positive control)" $
            map (\s -> retryReply methodGet s []) [502, 503, 504] @?= [True, True, True]
        , testCase "a POST, PUT, PATCH or DELETE is never retried on a status" $
            [retryReply m 503 [] | m <- [methodPost, methodPut, methodPatch, methodDelete]]
                @?= [False, False, False, False]
        , testCase "a GET is not retried on other statuses" $
            map (\s -> retryReply methodGet s []) [200, 400, 403, 404, 500] @?= replicate 5 False
        , testCase "a challenge is never retried" $
            retryReply methodGet 503 [("cf-mitigated", "challenge")] @?= False
        , testCase "a GET is retried when the connection fails; a POST is not" $ do
            request <- Http.parseRequest "http://127.0.0.1:1/x"
            let timeout = Http.HttpExceptionRequest request Http.ConnectionTimeout
            retryException methodGet (toException timeout) @?= True
            retryException methodPost (toException timeout) @?= False
            retryException methodGet (toException $ Req.VanillaHttpException timeout) @?= True
            retryException methodPost (toException $ Req.VanillaHttpException timeout) @?= False
        , testCase "a GET is not retried on a non-transient exception" $ do
            request <- Http.parseRequest "http://127.0.0.1:1/x"
            let tooMany = Http.HttpExceptionRequest request $ Http.TooManyRedirects []
            retryException methodGet (toException tooMany) @?= False
        ]
