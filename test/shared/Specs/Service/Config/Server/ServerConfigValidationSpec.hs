module Specs.Service.Config.Server.ServerConfigValidationSpec where

import qualified Data.ByteString as BS
import Test.Hspec

import Shared.Constant.DummyRsaPrivateKey
import Shared.Localization.Messages.Internal
import Shared.Model.Config.WizardServerConfig
import Shared.Model.Error.Error
import Shared.Util.Crypto (readRSAPrivateKey)
import WizardServer.Model.Context.ServerContext
import WizardServer.Service.Config.Server.ServerConfigValidation

serverConfigValidationSpec :: ServerContext -> Spec
serverConfigValidationSpec serverContext =
  describe "ServerConfigValidation" $ do
    let testConfig = serverContext.serverConfig
    describe "isTestRsaPrivateKey" $ do
      it "recognizes the public test key" $
        isTestRsaPrivateKey testConfig.general.rsaPrivateKey `shouldBe` True
      it "does not take another key for the test key" $ do
        Just config <- withOwnRsaPrivateKey testConfig
        fmap isTestRsaPrivateKey [config.general.rsaPrivateKey, dummyRsaPrivateKey] `shouldBe` [False, False]
    describe "validateServerConfig" $ do
      it "accepts the test key when an own key is not required" $
        errorOf (validateServerConfig testConfig) `shouldBe` Nothing
      it "refuses the test key when an own key is required" $
        errorOf (validateServerConfig (requiringOwnRsaKey testConfig))
          `shouldBe` Just (GeneralServerError _ERROR_SERVICE_CONFIG__VALIDATION_REQUIRED_OWN_RSA_PRIVATE_KEY)
      it "accepts an own key when an own key is required" $ do
        Just config <- withOwnRsaPrivateKey (requiringOwnRsaKey testConfig)
        errorOf (validateServerConfig config) `shouldBe` Nothing

errorOf :: Either AppError ServerConfig -> Maybe AppError
errorOf = either Just (const Nothing)

requiringOwnRsaKey :: ServerConfig -> ServerConfig
requiringOwnRsaKey = withGeneral (\general -> general {requireOwnRsaKey = True})

withOwnRsaPrivateKey :: ServerConfig -> IO (Maybe ServerConfig)
withOwnRsaPrivateKey config = do
  pem <- BS.readFile "test/shared/Fixtures/other-rsa-private-key.pem"
  return $ (\rsaPrivateKey -> withGeneral (\general -> general {rsaPrivateKey = rsaPrivateKey}) config) <$> readRSAPrivateKey pem

withGeneral :: (ServerConfigGeneral -> ServerConfigGeneral) -> ServerConfig -> ServerConfig
withGeneral change config = config {general = change config.general}
