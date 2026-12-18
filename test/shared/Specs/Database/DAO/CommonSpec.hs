module Specs.Database.DAO.CommonSpec where

import Data.IORef (readIORef)
import qualified Data.List as L
import Test.Hspec hiding (shouldBe)
import Test.Hspec.Expectations.Pretty

import Shared.Database.DAO.Common
import Shared.Database.DAO.User.UserTokenDAO
import Shared.Model.Common.Sort
import Shared.Model.Config.ServerConfig (ServerConfigLogging (..))
import Shared.Model.Config.WizardServerConfig
import Shared.Model.Sentry.SentryEvent
import WizardServer.Model.Context.RequestContext

import Specs.Common

daoCommonSpec =
  describe "DAO Common" $ do
    describe "mapSort" $
      it "renders every sort in one ORDER BY" $
        mapSort [Sort "name" Ascending, Sort "createdAt" Descending]
          `shouldBe` "ORDER BY name asc , created_at desc "
    describe "mapSortWithCustomMapping" $ do
      it "renders every sort in one ORDER BY" $
        mapSortWithCustomMapping [Sort "name" Ascending, Sort "createdAt" Descending] []
          `shouldBe` "ORDER BY name asc , created_at desc "
      it "applies the custom mapping to every sort" $
        mapSortWithCustomMapping [Sort "name" Ascending, Sort "owner" Descending] [("owner", "owner_name")]
          `shouldBe` "ORDER BY name asc , owner_name desc "

daoCommonLoggingSpec requestContext =
  describe "DAO Common logging" $ do
    it "logs a query without the values of its parameters" $ do
      -- WHEN:
      _ <- runInContext (findUserTokensByValue "query-secret") requestContext
      -- THEN:
      messages <- fmap (.message) <$> readIORef requestContext.breadcrumbs
      filter ("query-secret" `L.isInfixOf`) messages `shouldBe` []
      any ("SELECT * FROM user_token WHERE" `L.isInfixOf`) messages `shouldBe` True
    it "logs the values of the parameters with logging.databaseDebug" $ do
      -- GIVEN:
      let config = requestContext.serverConfig
      let logging = (config.logging :: ServerConfigLogging) {databaseDebug = True}
      let debugContext = requestContext {serverConfig = config {logging = logging} :: ServerConfig} :: RequestContext
      -- WHEN:
      _ <- runInContext (findUserTokensByValue "debug-value") debugContext
      -- THEN:
      messages <- fmap (.message) <$> readIORef debugContext.breadcrumbs
      any ("debug-value" `L.isInfixOf`) messages `shouldBe` True
