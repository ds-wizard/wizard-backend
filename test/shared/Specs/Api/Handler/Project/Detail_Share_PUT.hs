module Specs.Api.Handler.Project.Detail_Share_PUT (
  detail_share_PUT,
) where

import Data.Aeson (encode)
import qualified Data.ByteString.Char8 as BS
import qualified Data.UUID as U
import Network.HTTP.Types
import Network.Wai (Application)
import Test.Hspec
import Test.Hspec.Wai hiding (shouldRespondWith)
import Test.Hspec.Wai.Matcher

import Shared.Api.Resource.Error.ErrorJM ()
import Shared.Api.Resource.Project.Invitation.ProjectInvitationChangeDTO
import Shared.Api.Resource.Project.ProjectShareChangeDTO
import Shared.Constant.Workspace
import Shared.Database.DAO.Project.Invitation.ProjectInvitationDAO
import Shared.Database.DAO.Project.ProjectDAO
import Shared.Database.DAO.Project.ProjectEventDAO
import Shared.Database.DAO.User.UserGroupDAO
import Shared.Database.DAO.Workspace.WorkspaceMembershipDAO
import qualified Shared.Database.Migration.Development.DocumentTemplate.DocumentTemplateMigration as TML
import Shared.Database.Migration.Development.Project.Data.ProjectInvitations
import Shared.Database.Migration.Development.Project.Data.Projects
import qualified Shared.Database.Migration.Development.Project.ProjectMigration as PRJ
import Shared.Database.Migration.Development.User.Data.UserGroups
import Shared.Database.Migration.Development.User.Data.WizardUsers
import qualified Shared.Database.Migration.Development.User.UserMigration as U
import Shared.Localization.Messages.Project.Public
import Shared.Localization.Messages.Public
import Shared.Localization.Messages.Workspace.Public
import Shared.Model.Error.Error
import Shared.Model.Project.Acl.ProjectPerm
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Project
import Shared.Model.User.User
import Shared.Model.User.UserGroup
import Shared.Service.Project.Invitation.ProjectInvitationService (invitationRateLimit)
import Shared.Service.Project.ProjectMapper
import Shared.Util.Uuid
import WizardServer.Model.Context.RequestContext

import SharedTest.Specs.Api.Common
import SharedTest.Specs.Api.Mail
import Specs.Api.Handler.Common
import Specs.Api.Handler.Project.Common
import Specs.Api.Handler.Workspace.Common
import Specs.Common

-- ------------------------------------------------------------------------
-- PUT /api/projects/{projectUuid}/share
-- ------------------------------------------------------------------------
detail_share_PUT :: RequestContext -> SpecWith ((), Application)
detail_share_PUT requestContext =
  describe "PUT /api/projects/{projectUuid}/share" $ do
    test_200 requestContext
    test_400 requestContext
    test_401 requestContext
    test_403 requestContext
    test_404 requestContext

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
reqMethod = methodPut

reqUrlT projectUuid = BS.pack $ "/api/projects/" ++ U.toString projectUuid ++ "/share"

reqHeadersT authHeader = authHeader ++ [reqCtHeader]

reqDtoT project =
  ProjectShareChangeDTO
    { visibility = project.visibility
    , sharing = project.sharing
    , permissions = fmap toProjectPermChangeDTO project.permissions
    , invitations = Nothing
    }

reqBodyT project = encode $ reqDtoT project

reqInvitationDtoT project invitations = (reqDtoT project) {invitations = Just invitations} :: ProjectShareChangeDTO

runShareMigrations requestContext = do
  runInContextIO U.runMigration requestContext
  runInContextIO TML.runMigration requestContext
  runInContextIO PRJ.runMigration requestContext

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_200 requestContext = do
  create_test_200
    "HTTP 200 OK (Owner, Private)"
    requestContext
    project1
    project1ShareEdited
    project1Events
    project1Ctn
    []
    True
    [reqAuthHeader]
    False
  create_test_200
    "HTTP 200 OK (Owner, VisibleView)"
    requestContext
    project2
    project2ShareEdited
    project2Events
    project2Ctn
    []
    False
    [reqAuthHeader]
    False
  create_test_200
    "HTTP 200 OK (Non-Owner, Private, Sharing, Anonymous Enabled)"
    requestContext
    project10
    project10EditedShare
    project10Events
    project10Ctn
    [project10NikolaEditProjectPermDto]
    False
    [reqNonAdminAuthHeader]
    True

  it "HTTP 200 OK (new invitation)" $
    -- GIVEN: Prepare request
    do
      let reqDto = reqInvitationDtoT project1 [project1InvitationChange]
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode reqDto
      -- AND: Run migrations
      runShareMigrations requestContext
      -- WHEN: Call API
      response <- request reqMethod (reqUrlT project1.uuid) (reqHeadersT [reqAuthHeader]) (encode reqDto)
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertExistenceOfProjectInDB requestContext project1 project1Events
      assertProjectInvitationsInDB requestContext project1.uuid [project1InvitationChange]
      hash <- findProjectInvitationHash requestContext project1.uuid project1InvitationChange.email
      assertMailsInDB requestContext [projectInvitationMail project1InvitationChange.email "Editor" hash]
      assertProjectInvitationSendsInDB requestContext 1
  it "HTTP 200 OK (e-mail of a workspace member becomes a permission)" $
    -- GIVEN: Prepare request
    do
      let reqDto = reqInvitationDtoT project1 [ProjectInvitationChangeDTO {email = "Nikola.Tesla@example.com", perms = commentatorPermissions}]
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeader : resCorsHeaders
      let expProject = project1 {permissions = [project1AlbertEditProjectPerm, project1NikolaProjectPerm {perms = commentatorPermissions} :: ProjectPerm]} :: Project
      let expBody = encode (reqInvitationDtoT expProject [])
      -- AND: Run migrations
      runShareMigrations requestContext
      -- WHEN: Call API
      response <- request reqMethod (reqUrlT project1.uuid) (reqHeadersT [reqAuthHeader]) (encode reqDto)
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertExistenceOfProjectInDB requestContext expProject project1Events
      assertProjectInvitationsInDB requestContext project1.uuid []
      assertMailsInDB requestContext [wizardMail "projectInvitation" userNikola.uuid []]
      assertProjectInvitationSendsInDB requestContext 0
  it "HTTP 200 OK (e-mail of a user outside the workspace becomes an invitation)" $
    -- GIVEN: Prepare request
    do
      let invitation = ProjectInvitationChangeDTO {email = userNikola.email, perms = viewerPermissions}
      let reqDto = reqInvitationDtoT project1 [invitation]
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode reqDto
      -- AND: Run migrations
      runShareMigrations requestContext
      runInContextIO (deleteWorkspaceMembership defaultWorkspaceUuid userNikola.uuid) requestContext
      -- WHEN: Call API
      response <- request reqMethod (reqUrlT project1.uuid) (reqHeadersT [reqAuthHeader]) (encode reqDto)
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertExistenceOfProjectInDB requestContext project1 project1Events
      assertProjectInvitationsInDB requestContext project1.uuid [invitation]
      hash <- findProjectInvitationHash requestContext project1.uuid invitation.email
      assertMailsInDB requestContext [projectInvitationMail invitation.email "Viewer" hash]
  it "HTTP 200 OK (changed permissions of an invitation)" $
    -- GIVEN: Prepare request
    do
      let invitation = project1InvitationChange {perms = ownerPermissions} :: ProjectInvitationChangeDTO
      let reqDto = reqInvitationDtoT project1 [invitation]
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode reqDto
      -- AND: Run migrations
      runShareMigrations requestContext
      runInContextIO (insertProjectInvitation project1Invitation) requestContext
      -- WHEN: Call API
      response <- request reqMethod (reqUrlT project1.uuid) (reqHeadersT [reqAuthHeader]) (encode reqDto)
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertProjectInvitationsInDB requestContext project1.uuid [invitation]
      assertProjectInvitationRenewedInDB requestContext project1Invitation
      hash <- findProjectInvitationHash requestContext project1.uuid invitation.email
      liftIO $ hash `shouldNotBe` project1Invitation.hash
      assertMailsInDB requestContext [projectInvitationMail invitation.email "Owner" hash]
  it "HTTP 200 OK (unchanged invitation is not sent again)" $
    -- GIVEN: Prepare request
    do
      let reqDto = reqInvitationDtoT project1 [project1InvitationChange]
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode reqDto
      -- AND: Run migrations
      runShareMigrations requestContext
      runInContextIO (insertProjectInvitation project1Invitation) requestContext
      -- WHEN: Call API
      response <- request reqMethod (reqUrlT project1.uuid) (reqHeadersT [reqAuthHeader]) (encode reqDto)
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertProjectInvitationsInDB requestContext project1.uuid [project1InvitationChange]
      assertMailsInDB requestContext []
  it "HTTP 200 OK (revoked invitation)" $
    -- GIVEN: Prepare request
    do
      let reqDto = reqInvitationDtoT project1 []
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode reqDto
      -- AND: Run migrations
      runShareMigrations requestContext
      runInContextIO (insertProjectInvitation project1Invitation) requestContext
      -- WHEN: Call API
      response <- request reqMethod (reqUrlT project1.uuid) (reqHeadersT [reqAuthHeader]) (encode reqDto)
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertProjectInvitationsInDB requestContext project1.uuid []
      assertMailsInDB requestContext []

create_test_200 title requestContext project projectEdited projectEvents projectContent permissions showComments authHeader anonymousEnabled =
  it title $
    -- GIVEN: Prepare request
    do
      let reqUrl = reqUrlT project.uuid
      let reqHeaders = reqHeadersT authHeader
      let reqBody = reqBodyT projectEdited
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = reqDtoT projectEdited
      let expBody = encode expDto
      -- AND: Run migrations
      runInContextIO U.runMigration requestContext
      runInContextIO TML.runMigration requestContext
      runInContextIO PRJ.runMigration requestContext
      runInContextIO (insertProject project10) requestContext
      runInContextIO (insertProjectEvents project10Events) requestContext
      -- AND: Enabled anonymous sharing
      updateAnonymousProjectSharing requestContext anonymousEnabled
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Find a result in DB
      assertExistenceOfProjectInDB requestContext projectEdited projectEvents

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_400 requestContext = do
  createInvalidJsonTest reqMethod (reqUrlT project3.uuid) "visibility"
  it "HTTP 400 BAD REQUEST (user is not a member of the workspace)" $
    -- GIVEN: Prepare request
    do
      let reqUrl = reqUrlT project1.uuid
      let reqHeaders = reqHeadersT [reqAuthHeader]
      let reqBody = reqBodyT (project1 {permissions = [project1AlbertEditProjectPerm, project1NikolaProjectPerm]} :: Project)
      -- AND: Prepare expectation
      let expStatus = 400
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode (UserError _ERROR_SERVICE_WORKSPACE__NOT_MEMBER)
      -- AND: Run migrations
      runInContextIO U.runMigration requestContext
      runInContextIO TML.runMigration requestContext
      runInContextIO PRJ.runMigration requestContext
      runInContextIO (deleteWorkspaceMembership defaultWorkspaceUuid userNikola.uuid) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Find a result in DB
      assertExistenceOfProjectInDB requestContext project1 project1Events
  it "HTTP 400 BAD REQUEST (user group of another workspace)" $
    -- GIVEN: Prepare request
    do
      let reqUrl = reqUrlT project1.uuid
      let reqHeaders = reqHeadersT [reqAuthHeader]
      let reqBody = reqBodyT (project1 {permissions = [project1AlbertEditProjectPerm, project1SecondWorkspaceGroupProjectPerm]} :: Project)
      -- AND: Prepare expectation
      let expStatus = 400
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode (UserError _ERROR_SERVICE_WORKSPACE__NOT_MEMBER)
      -- AND: Run migrations
      runInContextIO U.runMigration requestContext
      runInContextIO TML.runMigration requestContext
      runInContextIO PRJ.runMigration requestContext
      insertSecondWorkspace requestContext
      runInContextIO (insertUserGroup secondWorkspaceGroup) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Find a result in DB
      assertExistenceOfProjectInDB requestContext project1 project1Events

  create_test_400_invitation
    "HTTP 400 BAD REQUEST (invitations are disabled)"
    requestContext
    [project1InvitationChange]
    (UserError _ERROR_SERVICE_PROJECT_INVITATION__DISABLED)
    (updateInvitationsEnabled requestContext False)
  create_test_400_invitation
    "HTTP 400 BAD REQUEST (invitations are disabled, e-mail of a workspace member)"
    requestContext
    [ProjectInvitationChangeDTO {email = userNikola.email, perms = commentatorPermissions}]
    (UserError _ERROR_SERVICE_PROJECT_INVITATION__DISABLED)
    (updateInvitationsEnabled requestContext False)
  create_test_400_invitation
    "HTTP 400 BAD REQUEST (rate limit reached)"
    requestContext
    [project1InvitationChange]
    (UserError $ _ERROR_SERVICE_PROJECT_INVITATION__RATE_LIMIT invitationRateLimit)
    (insertProjectInvitationSends requestContext invitationRateLimit)
  create_test_400_invitation
    "HTTP 400 BAD REQUEST (invalid e-mail)"
    requestContext
    [project1InvitationChange {email = "jane.doe"} :: ProjectInvitationChangeDTO]
    (UserError $ _ERROR_VALIDATION__PROJECT_INVITATION_INVALID_EMAIL "jane.doe")
    (return ())
  create_test_400_invitation
    "HTTP 400 BAD REQUEST (duplicate e-mail)"
    requestContext
    [project1InvitationChange, project1InvitationChange {email = "Jane.Doe@example.com"} :: ProjectInvitationChangeDTO]
    (UserError $ _ERROR_VALIDATION__PROJECT_INVITATION_DUPLICATE_EMAIL project1InvitationChange.email)
    (return ())

create_test_400_invitation title requestContext invitations expError prepare =
  it title $
    -- GIVEN: Prepare request
    do
      let reqDto = (reqDtoT project1ShareEdited) {invitations = Just invitations} :: ProjectShareChangeDTO
      -- AND: Prepare expectation
      let expStatus = 400
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode expError
      -- AND: Run migrations
      runShareMigrations requestContext
      prepare
      -- WHEN: Call API
      response <- request reqMethod (reqUrlT project1.uuid) (reqHeadersT [reqAuthHeader]) (encode reqDto)
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertExistenceOfProjectInDB requestContext project1 project1Events
      assertProjectInvitationsInDB requestContext project1.uuid []
      assertMailsInDB requestContext []

project1NikolaProjectPerm :: ProjectPerm
project1NikolaProjectPerm = project1AlbertEditProjectPerm {memberUuid = userNikola.uuid} :: ProjectPerm

secondWorkspaceGroup :: UserGroup
secondWorkspaceGroup =
  bioGroup
    { uuid = u' "8d7c6b5a-4f3e-4d2c-9b1a-0f9e8d7c6b5a"
    , workspaceUuid = secondWorkspaceUuid
    }

project1SecondWorkspaceGroupProjectPerm :: ProjectPerm
project1SecondWorkspaceGroupProjectPerm =
  project1AlbertEditProjectPerm
    { memberType = UserGroupProjectPermType
    , memberUuid = secondWorkspaceGroup.uuid
    }

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_401 requestContext =
  createAuthTest reqMethod (reqUrlT project3.uuid) [reqCtHeader] (reqBodyT project1)

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_403 requestContext = do
  create_test_403
    "HTTP 403 FORBIDDEN (Non-Owner, Private)"
    requestContext
    project1
    project1ShareEdited
    "Administrate Project"
  create_test_403
    "HTTP 403 FORBIDDEN (Non-Owner, VisibleView)"
    requestContext
    project2
    project2ShareEdited
    "Administrate Project"
  create_test_403
    "HTTP 403 FORBIDDEN (Non-Owner, Private, Sharing, Anonymous Disabled)"
    requestContext
    project10
    project10EditedShare
    "Administrate Project"

  it "HTTP 403 FORBIDDEN (Non-Owner, Private, Sharing, Anonymous Enabled, Invitations)" $
    -- GIVEN: Prepare request
    do
      let reqDto = reqInvitationDtoT project10EditedShare [project1InvitationChange]
      -- AND: Prepare expectation
      let expStatus = 403
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode (ForbiddenError $ _ERROR_VALIDATION__FORBIDDEN "Administrate Project")
      -- AND: Run migrations
      runShareMigrations requestContext
      runInContextIO (insertProject project10) requestContext
      updateAnonymousProjectSharing requestContext True
      -- WHEN: Call API
      response <- request reqMethod (reqUrlT project10.uuid) (reqHeadersT [reqNonAdminAuthHeader]) (encode reqDto)
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertProjectInvitationsInDB requestContext project10.uuid []

create_test_403 title requestContext project projectEdited reason =
  it title $
    -- GIVEN: Prepare request
    do
      let reqUrl = reqUrlT project.uuid
      let reqHeaders = reqHeadersT [reqNonAdminAuthHeader]
      let reqBody = reqBodyT projectEdited
      -- AND: Prepare expectation
      let expStatus = 403
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = ForbiddenError $ _ERROR_VALIDATION__FORBIDDEN reason
      let expBody = encode expDto
      -- AND: Run migrations
      runInContextIO U.runMigration requestContext
      runInContextIO TML.runMigration requestContext
      runInContextIO PRJ.runMigration requestContext
      runInContextIO (insertProject project10) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_404 requestContext =
  createNotFoundTest'
    reqMethod
    "/api/projects/f08ead5f-746d-411b-aee6-77ea3d24016a/share"
    (reqHeadersT [reqAuthHeader])
    (reqBodyT project1)
    "project"
    [("uuid", "f08ead5f-746d-411b-aee6-77ea3d24016a")]
