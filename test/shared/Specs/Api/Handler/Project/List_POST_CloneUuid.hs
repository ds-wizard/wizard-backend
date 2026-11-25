module Specs.Api.Handler.Project.List_POST_CloneUuid (
  list_POST_cloneUuid,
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
import Shared.Api.Resource.Project.ProjectCreateJM ()
import Shared.Api.Resource.Project.ProjectDTO
import Shared.Constant.Workspace
import Shared.Database.DAO.Project.ProjectDAO
import Shared.Database.DAO.Project.ProjectEventDAO
import Shared.Database.DAO.User.UserDAO
import Shared.Database.DAO.Workspace.WorkspaceMembershipDAO
import qualified Shared.Database.Migration.Development.DocumentTemplate.DocumentTemplateMigration as TML
import Shared.Database.Migration.Development.Project.Data.ProjectEvents
import Shared.Database.Migration.Development.Project.Data.ProjectReplies
import Shared.Database.Migration.Development.Project.Data.Projects
import qualified Shared.Database.Migration.Development.Project.ProjectMigration as PRJ
import Shared.Database.Migration.Development.User.Data.WizardUsers
import qualified Shared.Database.Migration.Development.User.UserMigration as U
import Shared.Localization.Messages.Public
import Shared.Model.Error.Error
import Shared.Model.Project.Project
import Shared.Model.User.RolePermission
import Shared.Model.User.User
import WizardServer.Model.Context.RequestContext

import SharedTest.Specs.Api.Common
import Specs.Api.Handler.Common
import Specs.Api.Handler.Project.Common
import Specs.Common

-- ------------------------------------------------------------------------
-- POST /api/projects?cloneUuid={projectUuid}
-- ------------------------------------------------------------------------
list_POST_cloneUuid :: RequestContext -> SpecWith ((), Application)
list_POST_cloneUuid requestContext =
  describe "POST /api/projects/{projectUuid}/clone" $ do
    test_201 requestContext
    test_201_not_member requestContext
    test_201_provenance requestContext
    test_401 requestContext
    test_403 requestContext
    test_404 requestContext

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
reqMethod = methodPost

reqUrlT projectUuid = BS.pack $ "/api/projects/" ++ U.toString projectUuid ++ "/clone"

reqHeadersT authHeader = [authHeader]

reqBody = ""

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_201 requestContext = do
  create_test_201 "HTTP 200 OK (Owner, Private)" requestContext project1Dto
  create_test_201 "HTTP 200 OK (Owner, VisibleView)" requestContext project2Dto
  create_test_201 "HTTP 200 OK (Non-Owner, VisibleEdit)" requestContext project3Dto

create_test_201 title requestContext project =
  it title $
    -- GIVEN: Prepare request
    do
      let reqUrl = reqUrlT project.uuid
      let reqHeaders = reqHeadersT reqAuthHeader
      -- AND: Prepare expectation
      let expStatus = 201
      let expHeaders = resCtHeaderPlain : resCorsHeadersPlain
      let expDto = project
      let expBody = encode expDto
      -- AND: Run migrations
      runInContextIO TML.runMigration requestContext
      runInContextIO PRJ.runMigration requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let (status, headers, resBody) = destructResponse response :: (Int, ResponseHeaders, ProjectDTO)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      compareProjectCloneDtos resBody expDto
      -- AND: Find a result in DB
      assertCountInDB findProjects requestContext 4

test_201_not_member requestContext =
  it "HTTP 201 CREATED (not a member of the project's workspace, no owner permission)" $ do
    -- GIVEN: Prepare request
    let reqUrl = reqUrlT project3.uuid
    let reqHeaders = reqHeadersT reqAuthHeader
    -- AND: Run migrations
    runInContextIO U.runMigration requestContext
    runInContextIO TML.runMigration requestContext
    runInContextIO PRJ.runMigration requestContext
    runInContextIO (deleteWorkspaceMembership defaultWorkspaceUuid userAlbert.uuid) requestContext
    -- WHEN: Call API
    response <- request reqMethod reqUrl reqHeaders reqBody
    -- THEN: Compare response with expectation
    let (status, _, resBody) = destructResponse response :: (Int, ResponseHeaders, ProjectDTO)
    assertResStatus status 201
    -- AND: Find a result in DB
    projectInDB <- getOneFromDB (findProjectByUuid resBody.uuid) requestContext
    runInContextIO U.runMigration requestContext
    liftIO $ projectInDB.permissions `shouldBe` []

test_201_provenance requestContext =
  it "HTTP 201 CREATED with a provenance" $ do
    -- GIVEN: Prepare request
    let reqUrl = reqUrlT project1.uuid
    let reqHeaders = reqHeadersT reqAuthHeader
    -- AND: Run migrations
    runInContextIO TML.runMigration requestContext
    runInContextIO PRJ.runMigration requestContext
    runInContextIO (insertProjectEvent (sre_rQ1Prefilled' project1.uuid)) requestContext
    -- WHEN: Call API
    response <- request reqMethod reqUrl reqHeaders reqBody
    -- THEN: Compare response with expectation
    let (status, _, resBody) = destructResponse response :: (Int, ResponseHeaders, ProjectDTO)
    assertResStatus status 201
    -- AND: Find a result in DB
    assertProjectReplyProvenanceInDB requestContext resBody.uuid (fst rQ1Prefilled) (Just rQ9Provenance)

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_401 requestContext = createAuthTest reqMethod (reqUrlT project3.uuid) [] reqBody

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_403 requestContext = do
  create_test_403 "HTTP 403 FORBIDDEN (Non-Owner, Private)" requestContext project1 "View Project"
  create_test_403_create requestContext

create_test_403_create requestContext =
  it "HTTP 403 FORBIDDEN (no projects.create in the project's workspace)" $
    -- GIVEN: Prepare request
    do
      let reqUrl = reqUrlT project3.uuid
      let reqHeaders = reqHeadersT reqAuthHeader
      -- AND: Prepare expectation
      let expStatus = 403
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode (ForbiddenError $ _ERROR_VALIDATION__MISSING_PERMISSION _PROJECTS_CREATE_ROLE_PERMISSION)
      -- AND: Run migrations
      runInContextIO U.runMigration requestContext
      runInContextIO TML.runMigration requestContext
      runInContextIO PRJ.runMigration requestContext
      runInContextIO (updateUserByUuid (userWithoutPerm requestContext.serverConfig _PROJECTS_CREATE_ROLE_PERMISSION)) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher

create_test_403 title requestContext project reason =
  it title $
    -- GIVEN: Prepare request
    do
      let reqUrl = reqUrlT project.uuid
      let reqHeaders = reqHeadersT reqNonAdminAuthHeader
      -- AND: Prepare expectation
      let expStatus = 403
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = ForbiddenError $ _ERROR_VALIDATION__FORBIDDEN reason
      let expBody = encode expDto
      -- AND: Run migrations
      runInContextIO U.runMigration requestContext
      runInContextIO TML.runMigration requestContext
      runInContextIO PRJ.runMigration requestContext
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
    "/api/projects/f08ead5f-746d-411b-aee6-77ea3d24016a/clone"
    (reqHeadersT reqAuthHeader)
    reqBody
    "project"
    [("uuid", "f08ead5f-746d-411b-aee6-77ea3d24016a")]
