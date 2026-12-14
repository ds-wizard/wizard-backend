module Specs.Integration.Http.TypeHint.RequestMapperSpec where

import qualified Data.Map.Strict as M
import Test.Hspec hiding (shouldBe)
import Test.Hspec.Expectations.Pretty

import Shared.Database.Migration.Development.KnowledgeModel.Data.Integrations
import Shared.Integration.Http.TypeHint.RequestMapper
import Shared.Model.Common.MapEntry
import Shared.Model.Http.HttpRequest
import Shared.Model.KnowledgeModel.KnowledgeModel

typeHintRequestMapperSpec =
  describe "RequestMapper" $
    describe "toHttpRequest" $ do
      it "rawQ in the URL is the search text before URL-encoding" $
        -- GIVEN: Integration
        do
          let integration = integrationWith "https://example.com/search?q={{ rawQ | replace(\"https://orcid.org/\", \"\") | urlencode }}" [] Nothing
          -- AND: Expectations
          let expectation = Right "https://example.com/search?q=0009-0008-0052-154X"
          -- WHEN:
          result <- toHttpRequest integration M.empty M.empty "https://orcid.org/0009-0008-0052-154X"
          -- THEN:
          fmap (.requestUrl) result `shouldBe` expectation
      it "q in the URL stays URL-encoded" $
        -- GIVEN: Integration
        do
          let integration = integrationWith "https://example.com/search?q={{ q }}" [] Nothing
          -- AND: Expectations
          let expectation = Right "https://example.com/search?q=a%20b%3Ac"
          -- WHEN:
          result <- toHttpRequest integration M.empty M.empty "a b:c"
          -- THEN:
          fmap (.requestUrl) result `shouldBe` expectation
      it "rawQ in the headers and the body is the search text" $
        -- GIVEN: Integration
        do
          let integration = integrationWith "https://example.com/search" [MapEntry "X-Q" "{{ rawQ }}"] (Just "{{ rawQ }}")
          -- AND: Expectations
          let expectation = Right (M.fromList [("X-Q", "text A:B & 50%")], "text A:B & 50%")
          -- WHEN:
          result <- toHttpRequest integration M.empty M.empty "text A:B & 50%"
          -- THEN:
          fmap (\request -> (request.requestHeaders, request.requestBody)) result `shouldBe` expectation

integrationWith :: String -> [MapEntry String String] -> Maybe String -> ApiIntegration
integrationWith url headers body = repositoryApi {requestUrl = url, requestHeaders = headers, requestBody = body}
