module Specs.Integration.Http.Common.HttpClientFactorySpec where

import Control.Exception (try)
import qualified Data.List as L
import Network.HTTP.Client (HttpException, httpLbs, parseRequest, requestHeaders)
import Test.Hspec

import Shared.Integration.Http.Common.HttpClientFactory
import Shared.Model.Config.ServerConfigDM (defaultLogging)

httpClientFactorySpec =
  describe "HttpClientFactory" $ do
    it "keeps the sensitive headers out of the error of a failed connection" $ do
      manager <- createHttpClientManager defaultLogging
      request <- parseRequest "http://127.0.0.1:1/bucket/object"
      result <- try (httpLbs request {requestHeaders = headers} manager)
      case result of
        Left (exception :: HttpException) -> do
          filter (`L.isInfixOf` show exception) secrets `shouldBe` []
          show exception `shouldContain` "application/json"
        Right _ -> expectationFailure "the connection to a closed port succeeded"
    it "redacts the values of the sensitive headers in the debug log" $
      fmap redactHeaderValue headers
        `shouldBe` [ ("Authorization", "<REDACTED>")
                   , ("X-Amz-Security-Token", "<REDACTED>")
                   , ("X-Api-Key", "<REDACTED>")
                   , ("Cookie", "<REDACTED>")
                   , ("Content-Type", "application/json")
                   ]
    it "redacts the body of a form request in the debug log" $ do
      request <- parseRequest "http://127.0.0.1:1/token"
      fmap (\contentType -> isFormRequest request {requestHeaders = [("Content-Type", contentType)]}) ["application/x-www-form-urlencoded", "application/json"]
        `shouldBe` [True, False]
  where
    headers =
      [ ("Authorization", "AWS4-HMAC-SHA256 Signature=signature-secret")
      , ("X-Amz-Security-Token", "session-secret")
      , ("X-Api-Key", "key-secret")
      , ("Cookie", "session=cookie-secret")
      , ("Content-Type", "application/json")
      ]
    secrets = ["signature-secret", "session-secret", "key-secret", "cookie-secret"]
