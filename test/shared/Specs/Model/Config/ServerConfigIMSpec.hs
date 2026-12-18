module Specs.Model.Config.ServerConfigIMSpec where

import Control.Exception (bracket_)
import qualified Data.ByteString.Char8 as BS
import System.Environment (setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import Test.Hspec

import Shared.Model.Config.ServerConfigIM
import Shared.Model.Config.WizardServerConfig
import Shared.Util.Crypto (readRSAPrivateKey)
import WizardServer.Model.Config.ServerConfigIM ()
import WizardServer.Model.Context.ServerContext

serverConfigIMSpec :: ServerContext -> Spec
serverConfigIMSpec serverContext =
  describe "ServerConfigIM" $ do
    let general = serverContext.serverConfig.general
    describe "applyRSAPrivateKeyEnvVariable" $ do
      it "applies a decodable key" $ do
        pem <- BS.readFile "test/shared/Fixtures/other-rsa-private-key.pem"
        key <- withEnv [("TEST_RSA_PRIVATE_KEY", BS.unpack pem)] (applyRSAPrivateKeyEnvVariable "TEST_RSA_PRIVATE_KEY" general.rsaPrivateKey id)
        Just key `shouldBe` readRSAPrivateKey pem
      it "keeps the configured key without the variable" $ do
        key <- applyRSAPrivateKeyEnvVariable "TEST_RSA_PRIVATE_KEY" general.rsaPrivateKey id
        key `shouldBe` general.rsaPrivateKey
      it "refuses to start when the variable cannot be decoded" $
        withEnv [("TEST_RSA_PRIVATE_KEY", "not a key")] (applyRSAPrivateKeyEnvVariable "TEST_RSA_PRIVATE_KEY" general.rsaPrivateKey id)
          `shouldThrow` (== ExitFailure 1)
    describe "applyEnv" $ do
      it "applies GENERAL_REQUIRE_OWN_RSA_KEY" $ do
        config <- withEnv [("GENERAL_REQUIRE_OWN_RSA_KEY", "True")] (applyEnv general)
        config.requireOwnRsaKey `shouldBe` True
      it "does not require an own key by default" $ do
        config <- applyEnv general
        config.requireOwnRsaKey `shouldBe` False

withEnv :: [(String, String)] -> IO a -> IO a
withEnv variables = bracket_ (mapM_ (uncurry setEnv) variables) (mapM_ (unsetEnv . fst) variables)
