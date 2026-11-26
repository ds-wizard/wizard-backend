module Specs.Service.User.UserServiceSpec where

import Test.Hspec hiding (shouldBe, shouldMatchList)
import Test.Hspec.Expectations.Pretty

import Shared.Constant.Tenant
import Shared.Database.DAO.Project.Invitation.ProjectInvitationDAO
import Shared.Database.DAO.Project.ProjectDAO
import Shared.Database.DAO.Settings.SettingsAuthenticationDAO
import Shared.Database.DAO.Tenant.WizardTenantDAO
import Shared.Database.DAO.Workspace.WorkspaceMembershipDAO
import Shared.Database.Migration.Development.OpenId.Data.OpenIdClients
import qualified Shared.Database.Migration.Development.OpenId.OpenIdClientMigration as OpenIdClient
import Shared.Database.Migration.Development.Project.Data.ProjectInvitations
import Shared.Database.Migration.Development.Project.Data.Projects
import Shared.Database.Migration.Development.Settings.Data.Settings
import Shared.Database.Migration.Development.Tenant.Data.WizardTenants
import Shared.Database.Migration.Development.User.Data.Roles
import Shared.Database.Migration.Development.User.Data.WizardUsers
import Shared.Database.Migration.Development.Workspace.Data.Workspaces
import Shared.Localization.Messages.Public
import Shared.Model.Error.Error
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Project
import Shared.Model.Settings.Settings
import Shared.Model.Tenant.Tenant
import Shared.Model.User.Role
import Shared.Model.User.User
import Shared.Model.Workspace.Workspace
import Shared.Model.Workspace.WorkspaceMembership
import Shared.Service.Project.Invitation.ProjectInvitationMapper
import Shared.Service.User.UserService
import WizardServer.Model.Context.RequestContext

import Specs.Api.Handler.ProjectInvitation.Common
import Specs.Common

userServiceIntegrationSpec requestContext =
  describe "User Service Integration" $ do
    describe "createUserFromOpenIdLogin" $ do
      it "Single-workspace tenant: the new user joins the default workspace with its default role" $
        -- GIVEN: Prepare data
        do
          runInContextIO OpenIdClient.runMigration requestContext
          -- WHEN:
          (Right user) <- runInContext createOpenIdUser requestContext
          -- THEN:
          (Right memberships) <- runInContext (findWorkspaceMembershipsByUserUuid user.uuid) requestContext
          fmap (\membership -> (membership.workspaceUuid, membership.roleUuid)) memberships `shouldBe` [(defaultWorkspace.uuid, defaultWorkspaceUserRole.uuid)]
      it "Multi-workspace tenant: the new user joins no workspace" $
        -- GIVEN: Prepare data
        do
          runInContextIO OpenIdClient.runMigration requestContext
          runInContextIO (updateTenantByUuid (defaultTenant {multiWorkspace = True})) requestContext
          -- WHEN:
          (Right user) <- runInContext createOpenIdUser requestContext
          -- THEN:
          (Right memberships) <- runInContext (findWorkspaceMembershipsByUserUuid user.uuid) requestContext
          memberships `shouldBe` []
      it "The project invitations of the user's email are claimed" $
        -- GIVEN: Prepare data
        do
          let invitation = project1Invitation {email = "open.id@example.com"} :: ProjectInvitation
          runInvitationMigrations requestContext invitation
          runInContextIO OpenIdClient.runMigration requestContext
          -- WHEN:
          (Right user) <- runInContext createOpenIdUser requestContext
          -- THEN:
          (Right project) <- runInContext (findProjectByUuid project1.uuid) requestContext
          project.permissions `shouldMatchList` (project1.permissions ++ [toInvitedPerm user.uuid invitation])
          (Right mInvitation) <- runInContext (findProjectInvitationByHash' invitation.hash) requestContext
          mInvitation `shouldBe` Nothing
      it "The project invitations of an inactive user's email are not claimed" $
        -- GIVEN: Prepare data
        do
          let invitation = project1Invitation {email = "open.id@example.com"} :: ProjectInvitation
          runInvitationMigrations requestContext invitation
          runInContextIO OpenIdClient.runMigration requestContext
          -- WHEN:
          (Right _) <- runInContext (createOpenIdUserWithActive False) requestContext
          -- THEN:
          (Right project) <- runInContext (findProjectByUuid project1.uuid) requestContext
          project.permissions `shouldMatchList` project1.permissions
          (Right mInvitation) <- runInContext (findProjectInvitationByHash' invitation.hash) requestContext
          mInvitation `shouldBe` Just invitation
    describe "registerUser" $
      it "Registration is disabled" $
        -- GIVEN: Prepare expectations
        do
          let expectation = Left . UserError . _ERROR_SERVICE_COMMON__FEATURE_IS_DISABLED $ "Registration"
          -- AND: Update config in DB
          runInContext (saveSettingsAuthentication defaultTenantUuid (settingsAuthentication {registrationEnabled = False} :: SettingsAuthentication)) requestContext
          -- WHEN:
          result <- runInContext (registerUser userJohnCreate Nothing) requestContext
          -- THEN:
          result `shouldBe` expectation

createOpenIdUser :: RequestContextM User
createOpenIdUser = createOpenIdUserWithActive True

createOpenIdUserWithActive :: Bool -> RequestContextM User
createOpenIdUserWithActive active = createUserFromOpenIdLogin defaultOpenIdClient "openid-external-id" "Open" "Id" "open.id@example.com" Nothing Nothing active Nothing
