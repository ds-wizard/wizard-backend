module Specs.Api.Handler.Project.Common where

import Data.Aeson (Value (..), toJSON)
import Data.Either (isLeft, isRight)
import Data.Foldable (traverse_)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Time
import qualified Data.UUID as U
import Test.Hspec
import Test.Hspec.Wai hiding (shouldRespondWith)

import Shared.Api.Resource.Error.ErrorJM ()
import Shared.Api.Resource.Project.Invitation.ProjectInvitationChangeDTO
import Shared.Constant.Tenant
import Shared.Database.DAO.DocumentTemplate.DocumentTemplateDAO
import Shared.Database.DAO.Package.KnowledgeModelPackageDAO
import Shared.Database.DAO.Project.Invitation.ProjectInvitationDAO
import Shared.Database.DAO.Project.Invitation.ProjectInvitationSendDAO
import Shared.Database.DAO.Project.ProjectDAO
import Shared.Database.DAO.Project.ProjectEventDAO
import Shared.Database.DAO.Settings.SettingsProjectsDAO
import Shared.Database.Migration.Development.DocumentTemplate.Data.DocumentTemplates
import Shared.Database.Migration.Development.KnowledgeModel.Data.Package.KnowledgeModelPackages
import Shared.Database.Migration.Development.Project.Data.Projects
import Shared.Database.Migration.Development.Settings.Data.Settings
import Shared.Database.Migration.Development.Tenant.Data.WizardTenants
import Shared.Database.Migration.Development.User.Data.WizardUsers
import Shared.Localization.Messages.Public
import Shared.Model.Error.Error
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Project
import Shared.Model.Project.ProjectContent
import Shared.Model.Project.ProjectReply
import Shared.Model.Settings.Settings
import Shared.Model.Tenant.Tenant
import Shared.Model.User.User
import Shared.Service.Project.Compiler.ProjectCompilerService
import Shared.Util.Date
import SharedTest.Specs.Api.Mail

import Specs.Common

-- --------------------------------
-- FIXTURES
-- --------------------------------
insertSameVersionsInWorkspace requestContext = do
  runInContextIO (insertPackage germanyKmPackageInWorkspace) requestContext
  runInContextIO (insertDocumentTemplate wizardDocumentTemplateInWorkspace) requestContext

-- --------------------------------
-- ASSERTS
-- --------------------------------
assertExistenceOfProjectInDB requestContext project projectEvents = do
  eProject <- runInContextIO (findProjectByUuid project.uuid) requestContext
  liftIO $ isRight eProject `shouldBe` True
  let (Right projectFromDb) = eProject
  liftIO $ projectFromDb.permissions `shouldMatchList` project.permissions
  compareProjectDtos (projectFromDb {permissions = []} :: Project) (project {permissions = []} :: Project)
  eProjectEvents <- runInContextIO (findProjectEventsByProjectUuid project.uuid) requestContext
  liftIO $ isRight eProjectEvents `shouldBe` True
  let (Right projectEventsFromDb) = eProjectEvents
  liftIO $ projectEventsFromDb `shouldBe` projectEvents

assertExistenceOfProjectContentInDB requestContext projectUuid content = do
  eProjectEvents <- runInContextIO (findProjectEventsByProjectUuid projectUuid) requestContext
  liftIO $ isRight eProjectEvents `shouldBe` True
  let (Right projectEventsFromDb) = eProjectEvents
  compareProjectContentDtos projectEventsFromDb content

assertProjectReplyValuesInDB requestContext projectUuid expValues = do
  eProjectEvents <- runInContextIO (findProjectEventListsByProjectUuid projectUuid) requestContext
  liftIO $ fmap (fmap (.value) . (.replies) . compileProjectEvents) eProjectEvents `shouldBe` Right (expValues :: M.Map String ReplyValue)

assertProjectReplyProvenanceInDB requestContext projectUuid path expProvenance = do
  eProjectEvents <- runInContextIO (findProjectEventListsByProjectUuid projectUuid) requestContext
  liftIO $ fmap (fmap (.provenance) . M.lookup path . (.replies) . compileProjectEvents) eProjectEvents `shouldBe` Right (Just (expProvenance :: Maybe ProjectEventProvenance))

assertAbsenceOfProjectInDB requestContext project = do
  eProject <- runInContextIO (findProjectByUuid project.uuid) requestContext
  liftIO $ isLeft eProject `shouldBe` True
  let (Left error) = eProject
  liftIO $
    error
      `shouldBe` NotExistsError
        ( _ERROR_DATABASE__ENTITY_NOT_FOUND
            "project"
            [("tenant_uuid", U.toString defaultTenant.uuid), ("uuid", U.toString project.uuid)]
        )

assertProjectInvitationsInDB requestContext projectUuid expInvitations = do
  eInvitations <- runInContextIO (findProjectInvitationsByProjectUuid projectUuid) requestContext
  liftIO $ fmap (fmap toInvitationChange) eInvitations `shouldBe` Right expInvitations
  where
    toInvitationChange invitation = ProjectInvitationChangeDTO {email = invitation.email, perms = invitation.perms}

assertProjectInvitationSendsInDB requestContext count = do
  eCount <- runInContextIO (countProjectInvitationSendsSince userAlbert.uuid (dt' 2000 1 1)) requestContext
  liftIO $ eCount `shouldBe` Right count

assertProjectInvitationRenewedInDB requestContext invitation = do
  now <- liftIO getCurrentTime
  eInvitation <- runInContextIO (findProjectInvitationByProjectUuidAndUuid invitation.projectUuid invitation.uuid) requestContext
  let Right invitationFromDb = eInvitation
  liftIO $ diffUTCTime invitationFromDb.expiresAt now > 13 * nominalDay `shouldBe` True
  liftIO $ diffUTCTime invitationFromDb.expiresAt now < 15 * nominalDay `shouldBe` True

-- --------------------------------
-- COMPARATORS
-- --------------------------------
compareProjectCreateDtos resDto expDto = do
  liftIO $ resDto.name `shouldBe` expDto.name
  liftIO $ resDto.visibility `shouldBe` expDto.visibility
  liftIO $ resDto.sharing `shouldBe` expDto.sharing
  liftIO $ resDto.knowledgeModelPackage `shouldBe` expDto.knowledgeModelPackage

compareProjectCreateFromTemplateDtos resDto expDto = do
  liftIO $ resDto.uuid `shouldNotBe` expDto.uuid
  liftIO $ resDto.name `shouldBe` expDto.name
  liftIO $ resDto.visibility `shouldBe` expDto.visibility
  liftIO $ resDto.sharing `shouldBe` expDto.sharing
  liftIO $ resDto.knowledgeModelState `shouldBe` expDto.knowledgeModelState
  liftIO $ resDto.documentTemplateState `shouldBe` expDto.documentTemplateState
  liftIO $ resDto.knowledgeModelPackage `shouldBe` expDto.knowledgeModelPackage

compareProjectCloneDtos resDto expDto = do
  liftIO $ resDto.uuid `shouldNotBe` expDto.uuid
  liftIO $ resDto.name `shouldBe` ("Copy of " ++ expDto.name)
  liftIO $ resDto.visibility `shouldBe` expDto.visibility
  liftIO $ resDto.sharing `shouldBe` expDto.sharing
  liftIO $ resDto.knowledgeModelState `shouldBe` expDto.knowledgeModelState
  liftIO $ resDto.documentTemplateState `shouldBe` expDto.documentTemplateState
  liftIO $ resDto.knowledgeModelPackage `shouldBe` expDto.knowledgeModelPackage

compareProjectCreateDtos' resDto expDto = do
  liftIO $ resDto.name `shouldBe` expDto.name
  liftIO $ resDto.phaseUuid `shouldBe` expDto.phaseUuid
  liftIO $ resDto.visibility `shouldBe` expDto.visibility
  liftIO $ resDto.sharing `shouldBe` expDto.sharing
  liftIO $ resDto.knowledgeModelState `shouldBe` expDto.knowledgeModelState
  liftIO $ resDto.documentTemplateState `shouldBe` expDto.documentTemplateState
  liftIO $ resDto.knowledgeModelPackage `shouldBe` expDto.knowledgeModelPackage
  liftIO $ resDto.selectedQuestionTagUuids `shouldBe` expDto.selectedQuestionTagUuids
  liftIO $ resDto.knowledgeModel `shouldBe` expDto.knowledgeModel
  liftIO $ resDto.replies `shouldBe` expDto.replies

compareProjectCreateDtos'' resDto expDto = do
  liftIO $ resDto.name `shouldBe` expDto.name
  liftIO $ resDto.phaseUuid `shouldBe` expDto.phaseUuid
  liftIO $ resDto.visibility `shouldBe` expDto.visibility
  liftIO $ resDto.sharing `shouldBe` expDto.sharing
  liftIO $ resDto.selectedQuestionTagUuids `shouldBe` expDto.selectedQuestionTagUuids
  liftIO $ resDto.knowledgeModel `shouldBe` expDto.knowledgeModel
  liftIO $ resDto.replies `shouldBe` expDto.replies

compareProjectDtos resDto expDto = liftIO $ resDto `shouldBe` expDto

compareProjectContentDtos resDto expDto =
  liftIO $ resDto `shouldBe` expDto

compareReportDtos resDto expDto = do
  liftIO $ resDto.totalReport `shouldBe` expDto.totalReport
  liftIO $ resDto.chapterReports `shouldBe` expDto.chapterReports

-- --------------------------------
-- HELPERS
-- --------------------------------
projectInvitationMail email role hash =
  wizardEmailMail
    "projectEmailInvitation"
    email
    [ ("projectUuid", toJSON project1.uuid)
    , ("workspaceUuid", toJSON project1.workspaceUuid)
    , ("projectName", toJSON project1.name)
    , ("ownerUuid", toJSON userAlbert.uuid)
    , ("roleName", toJSON (role :: String))
    , ("invitationHash", toJSON (hash :: String))
    , ("expirationDays", toJSON (14 :: Int))
    , ("inviteeEmail", Null)
    , ("ownerEmail", Null)
    ]

findProjectInvitationHash requestContext projectUuid email = do
  eInvitations <- runInContextIO (findProjectInvitationsByProjectUuid projectUuid) requestContext
  return $ either (const "") (maybe "" (.hash) . L.find ((== email) . (.email))) eInvitations

insertProjectInvitationSends requestContext count = do
  now <- liftIO getCurrentTime
  runInContextIO (traverse_ (const $ insertProjectInvitationSend userAlbert.uuid now) [1 .. count]) requestContext

updateInvitationsEnabled requestContext value = do
  let updated = settingsProjects {projectSharing = settingsProjects.projectSharing {invitationsEnabled = value}} :: SettingsProjects
  runInContextIO (saveSettingsProjects defaultTenantUuid Nothing updated) requestContext

updateAnonymousProjectSharing requestContext value = do
  let updated = settingsProjects {projectSharing = settingsProjects.projectSharing {anonymousEnabled = value}} :: SettingsProjects
  runInContextIO (saveSettingsProjects defaultTenantUuid Nothing updated) requestContext
