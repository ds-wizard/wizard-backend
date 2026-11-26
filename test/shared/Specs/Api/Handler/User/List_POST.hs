module Specs.Api.Handler.User.List_POST (
  list_POST,
) where

import Control.Monad (when)
import Data.Aeson (encode)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import qualified Data.UUID as U
import Network.HTTP.Types
import Network.Wai (Application)
import Test.Hspec
import Test.Hspec.Wai hiding (shouldRespondWith)
import Test.Hspec.Wai.Matcher

import Shared.Api.Resource.User.UserCreateDTO
import Shared.Api.Resource.User.UserDTO
import Shared.Api.Resource.User.UserJM ()
import Shared.Constant.Tenant
import Shared.Constant.Workspace
import Shared.Database.DAO.PersistentCommand.PersistentCommandDAO
import Shared.Database.DAO.Project.Invitation.ProjectInvitationDAO
import Shared.Database.DAO.Project.ProjectDAO
import Shared.Database.DAO.Settings.SettingsAuthenticationDAO
import Shared.Database.DAO.User.UserDAO
import Shared.Database.DAO.UserEmailLink.UserEmailLinkDAO
import Shared.Database.DAO.Workspace.WorkspaceMembershipDAO
import Shared.Database.Migration.Development.Locale.Data.Locales
import qualified Shared.Database.Migration.Development.Locale.LocaleMigration as LOC_Migration
import Shared.Database.Migration.Development.Project.Data.ProjectInvitations
import Shared.Database.Migration.Development.Project.Data.Projects
import Shared.Database.Migration.Development.Settings.Data.Settings
import Shared.Database.Migration.Development.User.Data.WizardUsers
import qualified Shared.Database.Migration.Development.UserEmailLink.UserEmailLinkMigration as ACK
import Shared.Localization.Messages.Project.Public
import Shared.Localization.Messages.Public
import Shared.Localization.Messages.WizardPublic
import Shared.Model.Error.Error
import Shared.Model.Locale.Locale
import Shared.Model.PersistentCommand.PersistentCommand
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Project
import Shared.Model.Settings.Settings
import Shared.Model.User.User
import Shared.Model.UserEmailLink.UserEmailLink
import Shared.Model.UserEmailLink.UserEmailLinkType
import Shared.Service.Project.Invitation.ProjectInvitationMapper
import WizardServer.Model.Context.RequestContext

import SharedTest.Specs.Api.Common
import Specs.Api.Handler.Common
import Specs.Api.Handler.ProjectInvitation.Common
import Specs.Api.Handler.User.Common
import Specs.Api.Handler.Workspace.Common
import Specs.Common

-- ------------------------------------------------------------------------
-- POST /api/users
-- ------------------------------------------------------------------------
list_POST :: RequestContext -> SpecWith ((), Application)
list_POST requestContext =
  describe "POST /api/users" $ do
    test_201 requestContext
    test_201_accept_language requestContext
    test_201_project_invitation requestContext
    test_400 requestContext

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
reqMethod = methodPost

reqUrl = "/api/users"

reqHeadersT authHeader = authHeader ++ [reqCtHeader]

reqDtoT dto = dto

reqBodyT dto = encode (reqDtoT dto)

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_201 requestContext = do
  create_test_201 "HTTP 201 CREATED (anonymous)" requestContext userJohnCreate userJohnCreateDS [] 1 False False
  create_test_201 "HTTP 201 CREATED (admin)" requestContext userJohnCreate userJohnCreate [reqAuthHeader] 0 True False
  create_test_201 "HTTP 201 CREATED (anonymous, multi-workspace tenant)" requestContext userJohnCreate userJohnCreateDS [] 1 False True
  create_test_201 "HTTP 201 CREATED (admin, multi-workspace tenant)" requestContext userJohnCreate userJohnCreate [reqAuthHeader] 0 True True

create_test_201 title requestContext reqDto expDto authHeaders persistentCommandCount userActive multiWorkspace =
  it title $
    -- GIVEN: Prepare request
    do
      let reqHeaders = reqHeadersT authHeaders
      let reqBody = reqBodyT reqDto
      -- GIVEN: Prepare expectation
      let expStatus = 201
      let expHeaders = resCorsHeadersPlain
      let expBody = encode expDto
      -- AND: Run migrations
      runInContextIO ACK.runMigration requestContext
      when multiWorkspace (enableMultiWorkspace requestContext)
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let (status, headers, resDto) = destructResponse response :: (Int, ResponseHeaders, UserDTO)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      compareUserCreateDtos resDto expDto userActive
      -- AND: Find result in DB and compare with expectation state
      assertCountInDB (findUserEmailLinks :: RequestContextM [UserEmailLink U.UUID UserEmailLinkType]) requestContext 1
      assertCountInDB findUsers requestContext 2
      assertCountInDB (findPersistentCommands :: RequestContextM [PersistentCommand U.UUID]) requestContext persistentCommandCount
      eMembership <- runInContextIO (findWorkspaceMembership' defaultWorkspaceUuid resDto.uuid) requestContext
      liftIO $ fmap isJust eMembership `shouldBe` Right (not multiWorkspace)

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_201_accept_language requestContext =
  it "HTTP 201 CREATED (anonymous, locale from Accept-Language)" $
    -- GIVEN: Prepare request
    do
      let reqHeaders = [reqCtHeader, ("Accept-Language", "de-AT,de;q=0.9,en;q=0.5")]
      let reqBody = reqBodyT userJohnCreate
      -- AND: Prepare expectation
      let expStatus = 201
      let expHeaders = resCorsHeadersPlain
      let expDto = userJohnCreateDS
      -- AND: Run migrations
      runInContextIO ACK.runMigration requestContext
      runInContextIO LOC_Migration.runMigration requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let (status, headers, resDto) = destructResponse response :: (Int, ResponseHeaders, UserDTO)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      compareUserCreateDtos resDto expDto False
      -- AND: Find result in DB and compare with expectation state
      user <- getOneFromDB (findUserByUuid resDto.uuid) requestContext
      liftIO $ user.locale `shouldBe` Just localeDe.uuid

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_201_project_invitation requestContext = do
  it "HTTP 201 CREATED (anonymous, project invitation of the same email)" $
    -- GIVEN: Prepare request
    do
      let reqDto = userJohnCreate {email = project1Invitation.email, projectInvitationHash = Just project1Invitation.hash} :: UserCreateDTO
      let reqBody = encode reqDto
      -- AND: Prepare expectation
      let expStatus = 201
      let expHeaders = resCorsHeadersPlain
      -- AND: Run migrations
      runInvitationMigrations requestContext project1Invitation
      runInContextIO (insertProjectInvitation project2Invitation) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl [reqCtHeader] reqBody
      -- THEN: Compare response with expectation
      let (status, headers, resDto) = destructResponse response :: (Int, ResponseHeaders, UserDTO)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      liftIO $ (resDto.email, resDto.active) `shouldBe` (project1Invitation.email, True)
      -- AND: Compare state in DB with expectation
      user <- getOneFromDB (findUserByUuid resDto.uuid) requestContext
      liftIO $ (isJust user.emailVerifiedAt, user.emailPending) `shouldBe` (True, Nothing)
      assertCountInDB (findPersistentCommands :: RequestContextM [PersistentCommand U.UUID]) requestContext 0
      project <- getOneFromDB (findProjectByUuid project1.uuid) requestContext
      liftIO $ project.permissions `shouldMatchList` (project1.permissions ++ [toInvitedPerm resDto.uuid project1Invitation])
      assertProjectInvitationAbsentInDB requestContext project1Invitation
      assertProjectInvitationPresentInDB requestContext project2Invitation
      assertProjectPermsInDB requestContext project2 project2.permissions
  it "HTTP 201 CREATED (anonymous, project invitation of another email)" $
    -- GIVEN: Prepare request
    do
      let reqDto = userJohnCreate {projectInvitationHash = Just project1Invitation.hash} :: UserCreateDTO
      let reqBody = encode reqDto
      -- AND: Prepare expectation
      let expStatus = 201
      let expHeaders = resCorsHeadersPlain
      -- AND: Run migrations
      runInvitationMigrations requestContext project1Invitation
      -- WHEN: Call API
      response <- request reqMethod reqUrl [reqCtHeader] reqBody
      -- THEN: Compare response with expectation
      let (status, headers, resDto) = destructResponse response :: (Int, ResponseHeaders, UserDTO)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      liftIO $ resDto.active `shouldBe` False
      -- AND: Compare state in DB with expectation
      assertCountInDB (findPersistentCommands :: RequestContextM [PersistentCommand U.UUID]) requestContext 1
      assertProjectPermsInDB requestContext project1 project1.permissions
      mInvitation <- getOneFromDB (findProjectInvitationByHash' project1Invitation.hash) requestContext
      liftIO $ fmap (.email) mInvitation `shouldBe` Just reqDto.email
  it "HTTP 201 CREATED (anonymous, project invitation of another email already invited)" $
    -- GIVEN: Prepare request
    do
      let reqDto = userJohnCreate {projectInvitationHash = Just project1Invitation.hash} :: UserCreateDTO
      let reqBody = encode reqDto
      let johnInvitation = project1Invitation {uuid = project16Invitation.uuid, email = reqDto.email, hash = project16Invitation.hash} :: ProjectInvitation
      -- AND: Prepare expectation
      let expStatus = 201
      let expHeaders = resCorsHeadersPlain
      -- AND: Run migrations
      runInvitationMigrations requestContext project1Invitation
      runInContextIO (insertProjectInvitation johnInvitation) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl [reqCtHeader] reqBody
      -- THEN: Compare response with expectation
      let (status, headers, resDto) = destructResponse response :: (Int, ResponseHeaders, UserDTO)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      -- AND: Compare state in DB with expectation
      assertProjectInvitationAbsentInDB requestContext project1Invitation
      assertProjectInvitationPresentInDB requestContext johnInvitation
  it "HTTP 201 CREATED (anonymous, project invitation, email already registered)" $
    -- GIVEN: Prepare request
    do
      let reqDto = userJohnCreate {email = userAlbert.email, projectInvitationHash = Just project1Invitation.hash} :: UserCreateDTO
      let reqBody = encode reqDto
      -- AND: Prepare expectation
      let expStatus = 201
      let expHeaders = resCorsHeadersPlain
      -- AND: Run migrations
      runInvitationMigrations requestContext project1Invitation
      users <- getOneFromDB findUsers requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl [reqCtHeader] reqBody
      -- THEN: Compare response with expectation
      let (status, headers, resDto) = destructResponse response :: (Int, ResponseHeaders, UserDTO)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      -- AND: Compare state in DB with expectation
      assertCountInDB findUsers requestContext (length users)
      assertProjectInvitationPresentInDB requestContext project1Invitation

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_400 requestContext = do
  createInvalidJsonTest reqMethod reqUrl "lastName"
  create_test_400_project_invitation
    "HTTP 400 BAD REQUEST if the project invitation does not exist"
    requestContext
    project1Invitation
    "Bm5wKq8Tz2LcVn4Rd7Hs1Jf6Yg3Pe9Xa"
    _ERROR_SERVICE_PROJECT_INVITATION__NOT_FOUND
  create_test_400_project_invitation
    "HTTP 400 BAD REQUEST if the project invitation has expired"
    requestContext
    expiredProject1Invitation
    expiredProject1Invitation.hash
    _ERROR_SERVICE_PROJECT_INVITATION__EXPIRED
  it "HTTP 400 BAD REQUEST if registration is disabled (project invitation)" $
    -- GIVEN: Prepare request
    do
      let reqDto = userJohnCreate {email = project1Invitation.email, projectInvitationHash = Just project1Invitation.hash} :: UserCreateDTO
      let reqBody = encode reqDto
      -- AND: Prepare expectation
      let expStatus = 400
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode (UserError (_ERROR_SERVICE_COMMON__FEATURE_IS_DISABLED "Registration"))
      -- AND: Run migrations
      runInvitationMigrations requestContext project1Invitation
      runInContextIO (saveSettingsAuthentication defaultTenantUuid (settingsAuthentication {registrationEnabled = False} :: SettingsAuthentication)) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl [reqCtHeader] reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      mUser <- getOneFromDB (findUserByEmail' reqDto.email) requestContext
      liftIO $ isNothing mUser `shouldBe` True
      assertProjectInvitationPresentInDB requestContext project1Invitation
      assertProjectPermsInDB requestContext project1 project1.permissions
  create_test_400_email_uniqueness
    "HTTP 400 BAD REQUEST if email is already registered (admin)"
    requestContext
    [reqAuthHeader]

create_test_400_project_invitation title requestContext invitation hash expError =
  it title $
    -- GIVEN: Prepare request
    do
      let reqDto = userJohnCreate {projectInvitationHash = Just hash} :: UserCreateDTO
      let reqBody = encode reqDto
      -- AND: Prepare expectation
      let expStatus = 400
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = UserError expError
      let expBody = encode expDto
      -- AND: Run migrations
      runInvitationMigrations requestContext invitation
      -- WHEN: Call API
      response <- request reqMethod reqUrl [reqCtHeader] reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      mUser <- getOneFromDB (findUserByEmail' reqDto.email) requestContext
      liftIO $ isNothing mUser `shouldBe` True
      assertProjectInvitationPresentInDB requestContext invitation

create_test_400_email_uniqueness title requestContext authHeaders =
  it title $
    -- GIVEN: Prepare request
    do
      let reqHeaders = reqHeadersT authHeaders
      let reqDto = userJohnCreate {email = userAlbert.email} :: UserCreateDTO
      let reqBody = encode reqDto
      -- AND: Prepare expectation
      let expStatus = 400
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = ValidationError [] (M.singleton "email" [_ERROR_VALIDATION__USER_EMAIL_UNIQUENESS reqDto.email])
      let expBody = encode expDto
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- AND: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
