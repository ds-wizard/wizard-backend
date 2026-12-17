module Specs.S3.CommonSpec where

import qualified Amazonka as AWS
import Control.Exception (bracket)
import Control.Monad (void, zipWithM_)
import qualified Data.ByteString.Lazy.Char8 as BSL
import Data.Either (isLeft, isRight)
import Data.Foldable (traverse_)
import qualified Data.List as L
import Data.Time
import Network.HTTP.Client
import Network.HTTP.Types
import Network.Minio (CredentialValue (..), listBuckets, runMinioWith)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import Test.Hspec

import Shared.Constant.Tenant
import Shared.Model.Config.ServerConfig
import Shared.Model.Config.WizardServerConfig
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
    describe "credentialsRefreshTime" $ do
      let now = UTCTime (fromGregorian 2026 12 17) 0
      it "refreshes 15 minutes before the credentials expire" $
        credentialsRefreshTime now (Just . AWS.Time $ addUTCTime (6 * 3600) now) `shouldBe` addUTCTime (6 * 3600 - 900) now
      it "refreshes credentials without an expiration after an hour" $
        credentialsRefreshTime now Nothing `shouldBe` addUTCTime 3600 now
    describe "toCredentialValue" $
      it "keeps the access key, the secret key and the session token" $ do
        let authEnv = AWS.AuthEnv (AWS.AccessKey "key") (AWS.Sensitive (AWS.SecretKey "secret")) (Just . AWS.Sensitive $ AWS.SessionToken "token") Nothing
        toCredentialValue authEnv `shouldBe` CredentialValue "key" "secret" (Just "token")
    describe "createS3Client" $ do
      let s3Config = requestContext.serverConfig'.s3
      it "signs with the configured username and password" $ do
        result <- listBucketsWith s3Config
        result `shouldSatisfy` isRight
      it "signs with the AWS default credential chain when the username is empty" $
        withAwsEnvKeys s3Config.username s3Config.password $ do
          result <- listBucketsWith (s3Config {username = "", password = ""} :: ServerConfigS3)
          result `shouldSatisfy` isRight
      it "ignores the password when the username is empty" $
        withAwsEnvKeys "unknown" "unknown" $ do
          result <- listBucketsWith (s3Config {username = ""} :: ServerConfigS3)
          result `shouldSatisfy` isLeft
  where
    listBucketsWith s3Config = do
      client <- createS3Client s3Config requestContext.httpClientManager'
      runMinioWith client listBuckets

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

withAwsEnvKeys :: String -> String -> IO a -> IO a
withAwsEnvKeys accessKeyId secretAccessKey action =
  bracket (traverse lookupEnv awsEnvVariables) (zipWithM_ restore awsEnvVariables) $ \_ -> do
    unsetEnv "AWS_SESSION_TOKEN"
    setEnv "AWS_ACCESS_KEY_ID" accessKeyId
    setEnv "AWS_SECRET_ACCESS_KEY" secretAccessKey
    action
  where
    awsEnvVariables = ["AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY", "AWS_SESSION_TOKEN"]
    restore name = maybe (unsetEnv name) (setEnv name)
