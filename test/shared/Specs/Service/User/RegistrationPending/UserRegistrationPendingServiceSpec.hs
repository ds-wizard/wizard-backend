module Specs.Service.User.RegistrationPending.UserRegistrationPendingServiceSpec where

import Data.Time
import Test.Hspec hiding (shouldBe, shouldMatchList)
import Test.Hspec.Expectations.Pretty

import Shared.Api.Resource.User.UserFromExternalDTO
import Shared.Constant.Tenant
import Shared.Database.DAO.Project.Invitation.ProjectInvitationDAO
import Shared.Database.DAO.Project.ProjectDAO
import Shared.Database.DAO.User.UserDAO
import Shared.Database.DAO.User.UserRegistrationPendingDAO
import Shared.Database.Mapping.User.UserRegistrationPendingServiceType ()
import Shared.Database.Migration.Development.OpenId.Data.OpenIdClients
import qualified Shared.Database.Migration.Development.OpenId.OpenIdClientMigration as OpenIdClient
import Shared.Database.Migration.Development.Project.Data.ProjectInvitations
import Shared.Database.Migration.Development.Project.Data.Projects
import Shared.Model.OpenId.OpenIdClient
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Project
import Shared.Model.User.User
import Shared.Model.User.UserRegistrationPending
import Shared.Model.User.UserRegistrationPendingServiceType
import Shared.Service.Project.Invitation.ProjectInvitationMapper
import Shared.Service.User.RegistrationPending.UserRegistrationPendingService
import Shared.Util.Uuid

import Specs.Api.Handler.ProjectInvitation.Common
import Specs.Common

userRegistrationPendingServiceSpec requestContext =
  describe "User Registration Pending Service" $
    describe "completeExternalRegistration" $ do
      it "The project invitations of the email verified by the identity provider are claimed" $
        -- GIVEN: Prepare data
        do
          runInvitationMigrations requestContext invitation
          runInContextIO OpenIdClient.runMigration requestContext
          runInContextIO (insertUserRegistrationPending (pendingRegistration (Just invitation.email))) requestContext
          -- WHEN:
          (Right _) <- runInContext (completeExternalRegistration reqDto Nothing Nothing) requestContext
          -- THEN:
          (Right user) <- runInContext (findUserByEmail invitation.email) requestContext
          (Right project) <- runInContext (findProjectByUuid project1.uuid) requestContext
          project.permissions `shouldMatchList` (project1.permissions ++ [toInvitedPerm user.uuid invitation])
          (Right mInvitation) <- runInContext (findProjectInvitationByHash' invitation.hash) requestContext
          mInvitation `shouldBe` Nothing
      it "The project invitations of an unverified email are not claimed" $
        -- GIVEN: Prepare data
        do
          runInvitationMigrations requestContext invitation
          runInContextIO OpenIdClient.runMigration requestContext
          runInContextIO (insertUserRegistrationPending (pendingRegistration Nothing)) requestContext
          -- WHEN:
          (Right _) <- runInContext (completeExternalRegistration reqDto Nothing Nothing) requestContext
          -- THEN:
          (Right project) <- runInContext (findProjectByUuid project1.uuid) requestContext
          project.permissions `shouldMatchList` project1.permissions
          (Right mInvitation) <- runInContext (findProjectInvitationByHash' invitation.hash) requestContext
          mInvitation `shouldBe` Just invitation

invitation :: ProjectInvitation
invitation = project1Invitation {email = "open.id@example.com"} :: ProjectInvitation

reqDto :: UserFromExternalDTO
reqDto = UserFromExternalDTO {hash = "Pr2mXc8Vt4KwZn6Lb1Hy9Dq3Fs7Gj5Ea", email = invitation.email, firstName = "Open", lastName = "Id"}

pendingRegistration :: Maybe String -> UserRegistrationPending UserRegistrationPendingServiceType
pendingRegistration mEmail =
  UserRegistrationPending
    { uuid = u' "5d7f9b1c-3e5a-4c7e-9a2b-6c8e0a2c4e6f"
    , hash = reqDto.hash
    , serviceType = OpenIdUserRegistrationPendingServiceType
    , providerUuid = defaultOpenIdClient.uuid
    , externalId = "openid-external-id"
    , externalLabel = Nothing
    , email = mEmail
    , firstName = Just "Open"
    , lastName = Just "Id"
    , imageUrl = Nothing
    , affiliation = Nothing
    , tenantUuid = defaultTenantUuid
    , createdAt = UTCTime (fromGregorian 2030 1 1) 0
    }
