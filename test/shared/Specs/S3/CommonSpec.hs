module Specs.S3.CommonSpec where

import Control.Monad (void)
import qualified Data.ByteString.Lazy.Char8 as BSL
import Data.Foldable (traverse_)
import qualified Data.List as L
import Data.Time
import Network.HTTP.Client
import Network.HTTP.Types
import Test.Hspec

import Shared.Constant.Tenant
import Shared.S3.Common

import Specs.Common

s3CommonSpec requestContext =
  describe "S3 Common" $ do
    describe "createPresignedGetObjectUrlWithFileName" $
      it "signs a download url of the object as an attachment with the file name" $ do
        -- GIVEN: Put an object
        runInContext (createMakeBucketFn >> createPutObjectFn downloadObject Nothing Nothing "content") requestContext
        -- WHEN:
        Right url <- runInContext (createPresignedGetObjectUrlWithFileName downloadObject 300 downloadFileName) requestContext
        -- THEN:
        req <- parseRequest url
        lookup "response-content-disposition" (parseQuery (queryString req)) `shouldBe` Just (Just "attachment; filename=\"report-2026-11-20.txt\"")
        manager <- newManager defaultManagerSettings
        response <- httpLbs req manager
        (statusCode (responseStatus response), responseBody response) `shouldBe` (200, BSL.pack "content")
        -- AND: Clean up
        void $ runInContext (createRemoveObjectFn downloadObject) requestContext
    describe "createListObjectsWithTenantFn" $
      it "lists every object under the prefix of the tenant with its modification time" $ do
        -- GIVEN: Put objects
        now <- getCurrentTime
        runInContext (createMakeBucketFn >> traverse_ putTenantObject (otherObject : listedObjects)) requestContext
        -- WHEN:
        Right objects <- runInContext (createListObjectsWithTenantFn defaultTenantUuid listedPrefix) requestContext
        -- THEN:
        Right expKeys <- runInContext (traverse (sanitizeObjectWithTenant defaultTenantUuid) listedObjects) requestContext
        L.sort (fmap fst objects) `shouldBe` L.sort expKeys
        all ((> addUTCTime (-60) now) . snd) objects `shouldBe` True
        -- AND: Clean up
        void $ runInContext (createRemoveObjectsWithPrefixWithTenantFn defaultTenantUuid listedPrefix >> createRemoveObjectWithTenantFn defaultTenantUuid otherObject) requestContext

downloadObject :: String
downloadObject = "s3-common-spec/download/content.txt"

downloadFileName :: String
downloadFileName = "report-2026-11-20.txt"

listedPrefix :: String
listedPrefix = "s3-common-spec/listed/"

listedObjects :: [String]
listedObjects = ["s3-common-spec/listed/first.txt", "s3-common-spec/listed/nested/second.txt"]

otherObject :: String
otherObject = "documents/s3-common-spec"

putTenantObject object = createPutObjectWithTenantFn defaultTenantUuid object Nothing Nothing "content"
