module Specs.S3.CommonSpec where

import qualified Amazonka as AWS
import Control.Exception (bracket)
import Control.Monad (zipWithM_)
import Data.Either (isLeft, isRight)
import Data.Time
import Network.Minio
import System.Environment (lookupEnv, setEnv, unsetEnv)
import Test.Hspec

import Shared.Model.Config.ServerConfig
import Shared.S3.Common

s3CommonSpec serverConfig manager =
  describe "S3 Common" $ do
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
      it "signs with the configured username and password" $ do
        result <- listBucketsWith serverConfig
        result `shouldSatisfy` isRight
      it "signs with the AWS default credential chain when the username is empty" $
        withAwsEnvKeys serverConfig.username serverConfig.password $ do
          result <- listBucketsWith (serverConfig {username = "", password = ""} :: ServerConfigS3)
          result `shouldSatisfy` isRight
      it "ignores the password when the username is empty" $
        withAwsEnvKeys "unknown" "unknown" $ do
          result <- listBucketsWith (serverConfig {username = ""} :: ServerConfigS3)
          result `shouldSatisfy` isLeft
  where
    listBucketsWith s3Config = do
      client <- createS3Client s3Config manager
      runMinioWith client listBuckets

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
