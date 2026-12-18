module Main where

import Control.Concurrent.MVar
import Control.Monad ((>=>))
import qualified Data.ByteString as BS
import Data.IORef (newIORef)
import qualified Data.Map.Strict as M
import Data.Maybe (fromJust)
import Data.Pool
import qualified Data.UUID as U
import Test.Hspec

import Shared.Cache.CacheFactory
import Shared.Constant.Resource
import Shared.Constant.Tenant
import Shared.Database.Connection
import Shared.Database.Migration.Development.User.Data.WizardUsers
import Shared.Integration.Http.Common.HttpClientFactory
import Shared.Integration.Http.Common.ServantClient
import Shared.Model.AuditLog.AuditLogSource
import Shared.Model.Config.ServerConfig
import Shared.Model.Config.WizardServerConfig
import Shared.Model.Context.ProgressReporter
import Shared.Model.Context.Scope
import Shared.S3.Common
import Shared.Service.Config.BuildInfo.BuildInfoConfigService
import Shared.Service.Config.Server.ServerConfigService
import Shared.Service.User.WizardUserMapper
import Shared.Service.Websocket.WebsocketRegistryService
import Shared.Util.Uuid
import WizardServer.Model.Context.RequestContext
import WizardServer.Model.Context.ServerContext
import WizardServer.Service.Config.Server.ServerConfigValidation

import Specs.Api.Handler.ApiKey.ApiSpec
import Specs.Api.Handler.ApiSpec
import Specs.Api.Handler.Bootstrap.ApiSpec
import Specs.Api.Handler.Document.ApiSpec
import Specs.Api.Handler.DocumentTemplate.ApiSpec
import Specs.Api.Handler.DocumentTemplateDraft.ApiSpec
import Specs.Api.Handler.DocumentTemplateDraft.Asset.ApiSpec
import Specs.Api.Handler.DocumentTemplateDraft.File.ApiSpec
import Specs.Api.Handler.DocumentTemplateDraft.Folder.ApiSpec
import Specs.Api.Handler.Domain.ApiSpec
import Specs.Api.Handler.ExternalLink.ApiSpec
import Specs.Api.Handler.Info.ApiSpec
import Specs.Api.Handler.KnowledgeModel.ApiSpec
import Specs.Api.Handler.KnowledgeModelEditor.ApiSpec
import Specs.Api.Handler.KnowledgeModelEditor.Detail_WS.WebsocketSpec
import Specs.Api.Handler.KnowledgeModelPackage.ApiSpec
import Specs.Api.Handler.KnowledgeModelSecret.ApiSpec
import Specs.Api.Handler.Locale.ApiSpec
import Specs.Api.Handler.Locale.Registry.ApiSpec
import Specs.Api.Handler.MailTemplateLocale.ApiSpec
import Specs.Api.Handler.MailTemplateLocale.Registry.ApiSpec
import Specs.Api.Handler.Mcp.ApiSpec
import Specs.Api.Handler.OpenIdClient.ApiSpec
import Specs.Api.Handler.PersistentCommand.ApiSpec
import Specs.Api.Handler.PluginSettings.ApiSpec
import Specs.Api.Handler.Prefab.ApiSpec
import Specs.Api.Handler.Project.ApiSpec
import Specs.Api.Handler.Project.Detail_WS.WebsocketSpec
import Specs.Api.Handler.ProjectCommentThread.ApiSpec
import Specs.Api.Handler.ProjectFile.ApiSpec
import Specs.Api.Handler.ProjectInvitation.ApiSpec
import Specs.Api.Handler.Role.ApiSpec
import Specs.Api.Handler.Settings.ApiSpec
import Specs.Api.Handler.Submission.ApiSpec
import Specs.Api.Handler.Swagger.ApiSpec
import Specs.Api.Handler.Tenant.ApiSpec
import Specs.Api.Handler.Tenant.Limit.ApiSpec
import Specs.Api.Handler.Tenant.Usage.ApiSpec
import Specs.Api.Handler.Token.ApiSpec
import Specs.Api.Handler.TypeHint.ApiSpec
import Specs.Api.Handler.User.ApiSpec
import Specs.Api.Handler.User.News.ApiSpec
import Specs.Api.Handler.User.Tour.ApiSpec
import Specs.Api.Handler.UserGroup.ApiSpec
import Specs.Api.Handler.Websocket.Common
import Specs.Api.Handler.Websocket.IdleTimeoutSpec
import Specs.Api.Handler.Websocket.MultiNodeSpec
import Specs.Api.Handler.Workspace.ApiSpec
import Specs.Api.Resource.Coordinate.CoordinateJMSpec
import Specs.Database.DAO.CommonSpec
import Specs.Database.DAO.PersistentCommand.PersistentCommandDAOSpec
import Specs.Database.DAO.Websocket.WebsocketConnectionDAOSpec
import Specs.Database.DAO.Websocket.WebsocketOutboxDAOSpec
import Specs.Database.Migration.Production.Migration_4_35_2.MigrationSpec
import Specs.Database.Migration.Production.Migration_5_0_0.MigrationSpec
import Specs.Database.Migration.Production.PermissionMappingSpec
import Specs.Integration.Http.Common.HttpClientFactorySpec
import Specs.Integration.Http.Common.HttpClientSpec
import Specs.Integration.Http.Common.ResponseMapperSpec
import Specs.Integration.Http.Common.SsrfProtectionSpec
import Specs.Integration.Http.TypeHint.RequestMapperSpec
import Specs.Model.Common.PageSpec
import Specs.Model.Config.ServerConfigIMSpec
import Specs.Model.KnowledgeModel.KnowledgeModelAccessorsSpec
import Specs.Model.PersistentCommand.Mail.MailCommandSpec
import Specs.S3.CommonSpec
import Specs.Service.Acl.AclServiceSpec
import Specs.Service.AuditLog.AuditLogServiceSpec
import Specs.Service.Config.Server.ServerConfigValidationSpec
import Specs.Service.Coordinate.CoordinateValidationSpec
import Specs.Service.Document.Context.DocumentContextHashSpec
import Specs.Service.Document.Context.DocumentContextServiceSpec
import Specs.Service.Document.DocumentServiceSpec
import Specs.Service.DocumentTemplate.DocumentTemplateUtilSpec
import Specs.Service.KnowledgeModel.Compiler.CompilerSpec
import Specs.Service.KnowledgeModel.Compiler.Modifier.ModifierSpec
import Specs.Service.KnowledgeModel.Editor.Event.EditorEventServiceSpec
import Specs.Service.KnowledgeModel.Editor.KnowledgeModelEditorServiceSpec
import Specs.Service.KnowledgeModel.KnowledgeModelFilterSpec
import Specs.Service.KnowledgeModel.KnowledgeModelServiceSpec
import Specs.Service.KnowledgeModel.Locale.Pot.PotFileServiceSpec
import Specs.Service.KnowledgeModel.Metamodel.Migrator.EventMigratorSpec
import Specs.Service.KnowledgeModel.Migration.Migrator.MigrationSpec
import qualified Specs.Service.KnowledgeModel.Migration.Migrator.SanitizerSpec as KM_SanitizerSpec
import Specs.Service.KnowledgeModel.Package.PackageUtilSpec
import Specs.Service.KnowledgeModel.Package.PackageValidationSpec
import Specs.Service.KnowledgeModel.Squash.SquasherSpec
import Specs.Service.Locale.LocaleServiceSpec
import Specs.Service.Locale.Registry.RegistryLocaleMapperSpec
import Specs.Service.Mail.MailerSpec
import Specs.Service.Mcp.Server.McpServerServiceSpec
import Specs.Service.PersistentCommand.PersistentCommandServiceSpec
import Specs.Service.Project.Cache.ProjectCacheServiceSpec
import Specs.Service.Project.Collaboration.ProjectCollaborationAclSpec
import Specs.Service.Project.Comment.ProjectCommentServiceSpec
import Specs.Service.Project.Compiler.ProjectCompilerServiceSpec
import Specs.Service.Project.Event.ProjectEventServiceSpec
import qualified Specs.Service.Project.Migration.Migrator.ChangeQTypeSanitizerSpec as PRJ_ChangeQTypeSanitizer
import qualified Specs.Service.Project.Migration.Migrator.MoveSanitizerSpec as PRJ_MoveSanitizerSpec
import qualified Specs.Service.Project.Migration.Migrator.SanitizerSpec as PRJ_SanitizerSpec
import Specs.Service.Project.Prefill.PrefillInterpreterSpec
import Specs.Service.Project.Prefill.PrefillRendererSpec
import Specs.Service.Project.Prefill.PrefillScopeSpec
import Specs.Service.Project.Prefill.ProjectPrefillMapperSpec
import Specs.Service.Project.ProjectAclSpec
import Specs.Service.Project.ProjectServiceSpec
import Specs.Service.Project.ProjectValidationSpec
import Specs.Service.Registry.Synchronization.RegistrySynchronizationServiceSpec
import Specs.Service.Report.ReportGeneratorSpec
import Specs.Service.Tenant.TenantValidationSpec
import Specs.Service.TypeHint.TypeHintServiceSpec
import Specs.Service.User.RegistrationPending.UserRegistrationPendingServiceSpec
import Specs.Service.User.UserServiceSpec
import Specs.Service.UserToken.UserTokenCommandExecutorSpec
import Specs.Service.UserToken.UserTokenServiceSpec
import Specs.Service.Workspace.CoordinateResolutionSpec
import Specs.Service.Workspace.WorkspaceScopeServiceSpec
import Specs.Util.DateSpec
import Specs.Util.GettextSpec
import Specs.Util.HttpSpec
import Specs.Util.JSON.CanonicalSpec
import Specs.Util.JinjaSpec
import Specs.Util.JsonSchemaSpec
import Specs.Util.ListSpec
import Specs.Util.LocaleCodeSpec
import Specs.Util.MapSpec
import Specs.Util.MathSpec
import Specs.Util.NumberSpec
import Specs.Util.SentrySpec
import Specs.Util.StringSpec
import Specs.Util.TokenSpec
import Specs.Util.UuidSpec
import TestMigration

hLoadConfig fileName loadFn callback = do
  eitherConfig <- loadFn fileName
  case eitherConfig of
    Left error -> do
      putStrLn $ "CONFIG: load failed (" ++ fileName ++ ")"
      putStrLn $ "CONFIG: can't load " ++ fileName ++ ". Maybe the file is missing or not well-formatted"
      putStrLn $ "CONFIG: " ++ show error
    Right config -> do
      putStrLn $ "CONFIG: '" ++ fileName ++ "' loaded"
      callback config

prepareWebApp runCallback =
  hLoadConfig serverConfigFileTest (BS.readFile >=> getServerConfig validateServerConfig) $ \serverConfig ->
    hLoadConfig buildInfoConfigFileTest getBuildInfoConfig $ \buildInfoConfig -> do
      shutdownFlag <- newEmptyMVar
      putStrLn $ "ENVIRONMENT: set to " `mappend` serverConfig.general.environment
      dbPool <- createDatabaseConnectionPool serverConfig.database
      putStrLn "DATABASE: connected"
      httpClientManager <- createHttpClientManager serverConfig.logging
      putStrLn "HTTP_CLIENT: created"
      restrictedHttpClientManager <- createRestrictedHttpClientManager serverConfig.logging serverConfig.httpClient.restricted.allowedHosts
      putStrLn "RESTRICTED_HTTP_CLIENT: created"
      s3Client <- createS3Client serverConfig.s3 httpClientManager
      putStrLn "S3_CLIENT: created"
      registryClient <- createRegistryClient serverConfig httpClientManager
      putStrLn "REGISTRY_CLIENT: created"
      cache <- createServerCache serverConfig
      putStrLn "CACHE: created"
      websocketRegistry <- createWebsocketRegistry
      nodeUuid <- generateUuid
      let serverContext =
            ServerContext
              { serverConfig = serverConfig
              , buildInfoConfig = buildInfoConfig
              , dbPool = dbPool
              , s3Client = s3Client
              , httpClientManager = httpClientManager
              , restrictedHttpClientManager = restrictedHttpClientManager
              , registryClient = registryClient
              , shutdownFlag = shutdownFlag
              , cache = cache
              , websocketRegistry = websocketRegistry
              , nodeUuid = nodeUuid
              }
      withResource dbPool $ \dbConnection -> do
        breadcrumbs <- newIORef []
        let requestContext =
              RequestContext
                { serverConfig = serverConfig
                , buildInfoConfig = buildInfoConfig
                , dbPool = dbPool
                , dbConnection = Just dbConnection
                , s3Client = s3Client
                , httpClientManager = httpClientManager
                , restrictedHttpClientManager = restrictedHttpClientManager
                , registryClient = registryClient
                , traceUuid = fromJust (U.fromString "2ed6eb01-e75e-4c63-9d81-7f36d84192c0")
                , breadcrumbs = breadcrumbs
                , currentTenantUuid = defaultTenantUuid
                , currentUser = Just . toDTO $ userAlbert
                , shutdownFlag = shutdownFlag
                , cache = cache
                , scope = NoScope
                , tenantMultiWorkspace = False
                , workspaceRoles = M.empty
                , auditLogSource = userAuditLogSource
                , websocketRegistry = websocketRegistry
                , nodeUuid = nodeUuid
                , progressReporter = noProgressReporter
                }
        putStrLn "DB: start creating schema"
        buildSchema requestContext
        putStrLn "DB: schema created"
        runWebsocketNode requestContext (runCallback serverContext requestContext)

main :: IO ()
main =
  prepareWebApp
    ( \serverContext requestContext ->
        hspec $ do
          describe "UNIT TESTING" $ do
            describe "API" $ do
              apiSpec
              coordinateJMSpec
            describe "DATABASE" $ do
              daoCommonSpec
              permissionMappingSpec
            describe "INTEGRATION" $
              describe "Http" $ do
                describe "Common" commonResponseMapperSpec
                describe "Common" ssrfProtectionSpec
                describe "Common" httpClientFactorySpec
                describe "TypeHint" typeHintRequestMapperSpec
            describe "MODEL" $ do
              pageSpec
              serverConfigIMSpec serverContext
              knowledgeModelAccessorsSpec
              mailCommandSpec
            describe "SERVICE" $ do
              aclServiceSpec
              describe "Config" $ serverConfigValidationSpec serverContext
              describe "Coordinate" coordinateValidationSpec
              describe "Document" documentContextHashSpec
              describe "Document Template" documentTemplateUtilSpec
              describe "KnowledgeModel" $ do
                describe "Metamodel" $
                  describe
                    "Migration"
                    eventMigratorSpec
                describe "Compiler" $ do
                  describe "Modifier" modifierSpec
                  compilerSpec
                describe "Locale" potFileServiceSpec
                describe "Package" packageUtilSpec
                describe "Squash" $ do squasherSpec
                knowledgeModelFilterSpec
              describe "Migration" $ do
                describe "Project" $ describe "Migration" $ do
                  PRJ_ChangeQTypeSanitizer.sanitizerSpec
                  PRJ_MoveSanitizerSpec.sanitizerSpec
              describe "Project" $ do
                describe "Event" $ do
                  projectCompilerServiceSpec
                  projectEventServiceSpec
                describe "Prefill" $ do
                  prefillInterpreterSpec
                  prefillRendererSpec
                  prefillScopeSpec
                  projectPrefillMapperSpec
                projectValidationSpec
              describe "Locale" registryLocaleMapperSpec
              describe "Report" reportGeneratorSpec
              describe "Tenant" tenantValidationSpec
            describe "UTIL" $ do
              dateSpec
              mapSpec
              mathSpec
              listSpec
              httpSpec
              sentrySpec
              stringSpec
              tokenSpec
              jinjaSpec
              jsonSchemaSpec
              canonicalSpec
              gettextSpec
              localeCodeSpec
              numberSpec
              uuidSpec
          before (resetDB requestContext) $ describe "INTEGRATION TESTING" $ do
            describe "API" $ do
              apiKeyAPI serverContext requestContext
              bootstrapAPI serverContext requestContext
              documentAPI serverContext requestContext
              documentTemplateAPI serverContext requestContext
              documentTemplateDraftAPI serverContext requestContext
              documentTemplateDraftFolderAPI serverContext requestContext
              documentTemplateDraftAssetAPI serverContext requestContext
              documentTemplateDraftFileAPI serverContext requestContext
              domainAPI serverContext requestContext
              externalLinkAPI serverContext requestContext
              infoAPI serverContext requestContext
              knowledgeModelAPI serverContext requestContext
              knowledgeModelEditorAPI serverContext requestContext
              knowledgeModelPackageAPI serverContext requestContext
              knowledgeModelSecretAPI serverContext requestContext
              localeAPI serverContext requestContext
              localeRegistryAPI serverContext requestContext
              mailTemplateLocaleAPI serverContext requestContext
              mailTemplateLocaleRegistryAPI serverContext requestContext
              mcpAPI serverContext requestContext
              openIdClientAPI serverContext requestContext
              persistentCommandAPI serverContext requestContext
              pluginSettingsAPI serverContext requestContext
              prefabAPI serverContext requestContext
              projectAPI serverContext requestContext
              projectCommentThreadAPI serverContext requestContext
              projectFileAPI serverContext requestContext
              projectInvitationAPI serverContext requestContext
              settingsAPI serverContext requestContext
              submissionAPI serverContext requestContext
              swaggerAPI serverContext requestContext
              tenantAPI serverContext requestContext
              tenantLimitAPI serverContext requestContext
              typeHintAPI serverContext requestContext
              tokenAPI serverContext requestContext
              usageAPI serverContext requestContext
              userAPI serverContext requestContext
              userNewsAPI serverContext requestContext
              userTourAPI serverContext requestContext
              roleAPI serverContext requestContext
              userGroupAPI serverContext requestContext
              workspaceAPI serverContext requestContext
            describe "DATABASE" $ do
              describe "Migration" $
                describe "Production" $ do
                  migration_4_35_2Spec requestContext
                  migration_5_0_0Spec requestContext
              daoCommonLoggingSpec requestContext
              persistentCommandDAOSpec requestContext
              websocketConnectionDAOSpec requestContext
              websocketOutboxDAOSpec requestContext
            describe "INTEGRATION" $ describe "Http" $ describe "Common" $ httpClientSpec requestContext
            describe "S3" $ s3CommonSpec requestContext
            describe "SERVICE" $ do
              documentServiceSpec requestContext
              documentContextServiceSpec requestContext
              describe "KnowledgeModel" $ do
                describe "Editor" $ do
                  describe "Migration" $ do
                    migratorSpec requestContext
                    KM_SanitizerSpec.sanitizerSpec requestContext
                  knowledgeModelEditorServiceSpec requestContext
                  editorEventServiceSpec requestContext
                describe "Package" $ packageValidationSpec requestContext
                knowledgeModelServiceSpec requestContext
              auditLogServiceSpec requestContext
              localeServiceIntegrationSpec requestContext
              mailerIntegrationSpec requestContext
              describe "Mcp" $ mcpServerServiceSpec requestContext
              persistentCommandServiceSpec requestContext
              projectEventServiceIntegrationSpec requestContext
              registrySynchronizationServiceSpec requestContext
              typeHintServiceSpec requestContext
              describe "Project" $ do
                describe "Migration" $
                  PRJ_SanitizerSpec.sanitizerIntegrationSpec requestContext
                projectAclSpec requestContext
                projectCacheServiceSpec requestContext
                projectCollaborationAclSpec requestContext
                projectCommentServiceSpec requestContext
                projectServiceSpec requestContext
              userRegistrationPendingServiceSpec requestContext
              userServiceIntegrationSpec requestContext
              userTokenCommandExecutorSpec requestContext
              userTokenServiceSpec requestContext
              describe "Workspace" $ do
                coordinateResolutionSpec requestContext
                workspaceScopeServiceSpec requestContext
            describe "WEBSOCKET" $ do
              knowledgeModelEditorWebsocketAPI requestContext
              projectWebsocketAPI requestContext
              multiNodeSpec requestContext
              idleTimeoutSpec requestContext
    )
