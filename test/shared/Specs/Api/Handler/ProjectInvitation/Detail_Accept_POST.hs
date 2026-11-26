module Specs.Api.Handler.ProjectInvitation.Detail_Accept_POST (
  detail_accept_POST,
) where

import Data.Aeson (encode)
import qualified Data.ByteString.Char8 as BS
import Network.HTTP.Types
import Network.Wai (Application)
import Test.Hspec
import Test.Hspec.Wai hiding (shouldRespondWith)
import Test.Hspec.Wai.Matcher

import Shared.Api.Resource.Error.ErrorJM ()
import Shared.Api.Resource.Project.Invitation.ProjectInvitationAcceptDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationAcceptJM ()
import Shared.Constant.Workspace
import Shared.Database.Migration.Development.Project.Data.ProjectInvitations
import Shared.Database.Migration.Development.Project.Data.Projects
import Shared.Database.Migration.Development.User.Data.WizardUsers
import Shared.Localization.Messages.Project.Public
import Shared.Model.Error.Error
import Shared.Model.Project.Acl.ProjectPerm
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Project
import Shared.Model.User.User
import Shared.Service.Project.Invitation.ProjectInvitationMapper
import WizardServer.Model.Context.RequestContext

import SharedTest.Specs.Api.Common
import Specs.Api.Handler.Common
import Specs.Api.Handler.Project.Common (updateInvitationsEnabled)
import Specs.Api.Handler.ProjectInvitation.Common

-- ------------------------------------------------------------------------
-- POST /api/project-invitations/{hash}/accept
-- ------------------------------------------------------------------------
detail_accept_POST :: RequestContext -> SpecWith ((), Application)
detail_accept_POST requestContext =
  describe "POST /api/project-invitations/{hash}/accept" $ do
    test_200 requestContext
    test_400 requestContext
    test_401 requestContext
    test_404 requestContext

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
reqMethod = methodPost

reqUrlT hash = BS.pack $ "/api/project-invitations/" ++ hash ++ "/accept"

reqUrl = reqUrlT project1Invitation.hash

reqHeaders = [reqIsaacAuthTokenHeader]

reqBody = ""

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_200 requestContext = do
  it "HTTP 200 OK" $
    -- GIVEN: Prepare expectation
    do
      let expStatus = 200
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = ProjectInvitationAcceptDTO {projectUuid = project1.uuid}
      let expBody = encode expDto
      -- AND: Run migrations
      runInvitationMigrations requestContext project1Invitation
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertProjectPermsInDB requestContext project1 (project1.permissions ++ [toInvitedPerm userIsaac.uuid project1Invitation])
      assertProjectInvitationAbsentInDB requestContext project1Invitation
  it "HTTP 200 OK if the user is not a member of the project's workspace" $
    -- GIVEN: Prepare expectation
    do
      let expStatus = 200
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = ProjectInvitationAcceptDTO {projectUuid = project16.uuid}
      let expBody = encode expDto
      -- AND: Run migrations
      runSecondWorkspaceInvitationMigrations requestContext
      -- WHEN: Call API
      response <- request reqMethod (reqUrlT project16Invitation.hash) reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertProjectPermsInDB requestContext project16 (project16.permissions ++ [toInvitedPerm userIsaac.uuid project16Invitation])
      assertWorkspaceMemberInDB requestContext secondWorkspaceUuid userIsaac.uuid
      assertProjectInvitationAbsentInDB requestContext project16Invitation
  it "HTTP 200 OK if the user already has a permission to the project" $
    -- GIVEN: Prepare expectation
    do
      let invitation = project1Invitation {perms = viewerPermissions} :: ProjectInvitation
      let expStatus = 200
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = ProjectInvitationAcceptDTO {projectUuid = project1.uuid}
      let expBody = encode expDto
      -- AND: Run migrations
      runInvitationMigrations requestContext invitation
      -- WHEN: Call API
      response <- request reqMethod reqUrl [reqAuthHeader] reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertProjectPermsInDB requestContext project1 project1.permissions
      assertProjectInvitationAbsentInDB requestContext invitation

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_400 requestContext = do
  create_test_400
    "HTTP 400 BAD REQUEST if the invitation has expired"
    requestContext
    expiredProject1Invitation
    (UserError _ERROR_SERVICE_PROJECT_INVITATION__EXPIRED)
    (return ())
  create_test_400
    "HTTP 400 BAD REQUEST if invitations are disabled"
    requestContext
    project1Invitation
    (UserError _ERROR_SERVICE_PROJECT_INVITATION__DISABLED)
    (updateInvitationsEnabled requestContext False)

create_test_400 title requestContext invitation expError prepare =
  it title $
    -- GIVEN: Prepare expectation
    do
      let expStatus = 400
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode expError
      -- AND: Run migrations
      runInvitationMigrations requestContext invitation
      prepare
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertProjectPermsInDB requestContext project1 project1.permissions
      assertProjectInvitationPresentInDB requestContext invitation

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_401 requestContext = createAuthTest reqMethod reqUrl [] reqBody

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_404 requestContext =
  createNotFoundTest'
    reqMethod
    (reqUrlT "unknownHash")
    [reqAuthHeader]
    reqBody
    "project_invitation"
    [("hash", "unknownHash")]
