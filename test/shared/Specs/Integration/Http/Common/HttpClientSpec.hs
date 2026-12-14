module Specs.Integration.Http.Common.HttpClientSpec where

import Data.IORef (readIORef)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Test.Hspec hiding (shouldBe)
import Test.Hspec.Expectations.Pretty

import Shared.Integration.Http.Common.HttpClient
import Shared.Model.Http.HttpRequest
import Shared.Model.Sentry.SentryEvent
import WizardServer.Model.Context.RequestContext ()

import Specs.Common

httpClientSpec requestContext =
  describe "HttpClient" $
    describe "runRequest'" $
      it "keeps the request headers and query out of the error of a failed connection" $ do
        -- GIVEN: Prepare a request to a closed port
        let request =
              HttpRequest
                { requestMethod = "GET"
                , requestUrl = "http://127.0.0.1:1/types?apikey=query-secret"
                , requestHeaders = M.fromList [("Api-Key", "header-secret")]
                , requestBody = ""
                , multipart = Nothing
                }
        -- WHEN:
        result <- runInContext (runRequest' request (const (Right ()))) requestContext
        breadcrumbs <- readIORef requestContext.breadcrumbs'
        -- THEN:
        let texts = either show (either id show) result : fmap (.message) breadcrumbs
        filter (\text -> any (`L.isInfixOf` text) ["header-secret", "query-secret"]) texts `shouldBe` []
