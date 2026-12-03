module Specs.Api.Handler.ApiSpec where

import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BSL
import qualified Data.HashMap.Strict.InsOrd as HM
import Data.Swagger (Swagger (..))
import Test.Hspec

import WizardServer.Api.Handler.Swagger.Api

declaredPaths :: [FilePath]
declaredPaths = HM.keys (swagger "0.0.0")._swaggerPaths

shouldServe :: [FilePath] -> Expectation
shouldServe = mapM_ (\path -> declaredPaths `shouldContain` [path])

apiSpec =
  describe "Wizard API" $ do
    it "renders the whole document with every schema" $
      BSL.length (encode (swagger "0.0.0")) `shouldSatisfy` (> 0)
    it "serves the feature endpoints flat" $
      shouldServe ["/projects", "/knowledge-model-packages", "/document-templates", "/type-hints", "/workspaces", "/workspaces/{uuid}/members/{userUuid}"]
    it "serves the management endpoints flat" $
      shouldServe ["/users", "/users/current/submission-props", "/user-groups/suggestions"]
    it "serves one bootstrap and the settings flat" $
      shouldServe ["/bootstrap", "/bootstrap/workspace", "/settings/support", "/settings/registry"]
    it "serves the registry locale pull" $
      shouldServe ["/locales/registry", "/locales/registry/{code}/pull", "/mail-template-locales/registry", "/mail-template-locales/registry/{code}/pull"]
    it "serves the plugin settings flat on both planes" $
      shouldServe ["/plugin-settings", "/plugin-settings/{pluginUuid}", "/users/current/plugin-settings/{pluginUuid}"]
    it "mounts neither the old config endpoints nor the fair-wizard ones" $
      filter (`elem` ["/configs/bootstrap", "/tenants/current/config", "/tenants/current/plugin-settings", "/tenants/current/plugin-settings/{pluginUuid}", "/settings/analytics", "/settings/look-and-feel/logo", "/registry/signup", "/registry/confirmation", "/workspaces/{uuid}/logo"]) declaredPaths `shouldBe` []
