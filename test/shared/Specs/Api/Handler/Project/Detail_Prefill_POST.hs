module Specs.Api.Handler.Project.Detail_Prefill_POST (
  detail_prefill_POST,
) where

import Data.Aeson (encode)
import qualified Data.ByteString.Char8 as BS
import Data.Foldable (traverse_)
import qualified Data.Map.Strict as M
import qualified Data.UUID as U
import Network.HTTP.Types
import Network.Wai (Application)
import Test.Hspec
import Test.Hspec.Wai hiding (shouldRespondWith)
import Test.Hspec.Wai.Matcher

import Shared.Api.Resource.Error.ErrorJM ()
import Shared.Api.Resource.Project.Prefill.ProjectPrefillDTO
import Shared.Api.Resource.Project.Prefill.ProjectPrefillJM ()
import Shared.Api.Resource.Project.Prefill.ProjectPrefillRequestDTO
import Shared.Api.Resource.Project.Prefill.ProjectPrefillRequestJM ()
import Shared.Database.DAO.Package.KnowledgeModelPackageEventDAO
import Shared.Database.DAO.Project.ProjectDAO
import Shared.Database.DAO.Project.ProjectEventDAO
import qualified Shared.Database.Migration.Development.DocumentTemplate.DocumentTemplateMigration as TML
import Shared.Database.Migration.Development.KnowledgeModel.Data.Package.KnowledgeModelPackages
import Shared.Database.Migration.Development.Project.Data.ProjectEvents
import Shared.Database.Migration.Development.Project.Data.ProjectPrefills
import Shared.Database.Migration.Development.Project.Data.ProjectReplies
import Shared.Database.Migration.Development.Project.Data.Projects
import qualified Shared.Database.Migration.Development.Project.ProjectMigration as PRJ
import qualified Shared.Database.Migration.Development.User.UserMigration as U
import Shared.Localization.Messages.Public
import Shared.Localization.Messages.User.Public
import Shared.Localization.Messages.WizardPublic
import Shared.Model.Error.Error
import Shared.Model.Project.Project
import Shared.Model.Project.ProjectReply
import Shared.Util.Uuid
import WizardServer.Model.Context.RequestContext

import SharedTest.Specs.Api.Common
import Specs.Api.Handler.Common
import Specs.Api.Handler.Project.Common
import Specs.Common

-- ------------------------------------------------------------------------
-- POST /api/projects/{uuid}/prefill
-- ------------------------------------------------------------------------
detail_prefill_POST :: RequestContext -> SpecWith ((), Application)
detail_prefill_POST requestContext =
  describe "POST /api/projects/{uuid}/prefill" $ do
    test_200 requestContext
    test_400 requestContext
    test_401 requestContext
    test_403 requestContext
    test_404 requestContext

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
reqMethod = methodPost

reqUrlT projectUuid = BS.pack $ "/api/projects/" ++ U.toString projectUuid ++ "/prefill"

reqUrl = reqUrlT project1.uuid

reqHeadersT authHeader = reqCtHeader : authHeader

reqHeaders = reqHeadersT [reqAuthHeader]

reqDto = projectPrefillChapterSourceRequest

reqBody = encode reqDto

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_200 requestContext = do
  create_test_200 "HTTP 200 OK" requestContext reqDto projectPrefillChapterSourceDto
  create_test_200 "HTTP 200 OK in the clear mode" requestContext projectPrefillListSourceClearRequest projectPrefillListSourceClearDto
  create_test_200 "HTTP 200 OK for a source without dependents" requestContext projectPrefillSingleRequest projectPrefillNoDependentsDto
  create_test_200_locked_list requestContext

create_test_200 title requestContext reqDto expDto =
  it title $
    -- GIVEN: Prepare request
    do
      let reqBody = encode reqDto
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode expDto
      -- AND: Run migrations
      runProjectMigrations requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertExistenceOfProjectContentInDB requestContext project1.uuid project1Events

create_test_200_locked_list requestContext =
  it "HTTP 200 OK for a locked list replaced by new items" $
    -- GIVEN: Prepare request
    do
      let reqBody = encode projectPrefillListSourceRequest
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeaderPlain : resCorsHeadersPlain
      -- AND: Run migrations
      runProjectMigrations requestContext
      runInContextIO (insertProjectEvent (sre_rQ13' project1.uuid)) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let (status, headers, resDto) = destructResponse response :: (Int, ResponseHeaders, ProjectPrefillDTO)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      liftIO $ resDto `shouldBe` projectPrefillListSourceDto (newItemUuid resDto)
      -- AND: Compare state in DB with expectation
      assertExistenceOfProjectContentInDB requestContext project1.uuid (project1Events ++ [sre_rQ13' project1.uuid])

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_400 requestContext = do
  createInvalidJsonTest reqMethod reqUrl "mode"
  create_test_400 "HTTP 400 BAD REQUEST if the source isn't an integration question" requestContext project1 (fst rQ1)
  create_test_400 "HTTP 400 BAD REQUEST if the question tags filter the source out" requestContext project1WithoutChapterSource chapterSourceQuestionPath

create_test_400 title requestContext project sourcePath =
  it title $
    -- GIVEN: Prepare request
    do
      let reqBody = encode (projectPrefillChapterSourceRequest {sourcePath = sourcePath} :: ProjectPrefillRequestDTO)
      -- AND: Prepare expectation
      let expStatus = 400
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = ValidationError [] (M.singleton "sourcePath" [_ERROR_VALIDATION__PROJECT_PREFILL_SOURCE sourcePath])
      let expBody = encode expDto
      -- AND: Run migrations
      runProjectMigrations requestContext
      runInContextIO (updateProjectByUuid project) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_401 requestContext = createMcpTokenTest requestContext reqMethod reqUrl [reqCtHeader] reqBody

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_403 requestContext = do
  create_test_403 "HTTP 403 FORBIDDEN (Non-Owner, Private)" requestContext project1 [reqNonAdminAuthHeader] (_ERROR_VALIDATION__FORBIDDEN "Edit Project")
  create_test_403 "HTTP 403 FORBIDDEN (Non-Owner, VisibleView)" requestContext project2 [reqNonAdminAuthHeader] (_ERROR_VALIDATION__FORBIDDEN "Edit Project")
  create_test_403 "HTTP 403 FORBIDDEN (Anonymous, Public)" requestContext project3 [] _ERROR_SERVICE_USER__MISSING_USER

create_test_403 title requestContext project authHeader reason =
  it title $
    -- GIVEN: Prepare request
    do
      let reqUrl = reqUrlT project.uuid
      let reqHeaders = reqHeadersT authHeader
      -- AND: Prepare expectation
      let expStatus = 403
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = ForbiddenError reason
      let expBody = encode expDto
      -- AND: Run migrations
      runProjectMigrations requestContext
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
    (reqUrlT (u' "f08ead5f-746d-411b-aee6-77ea3d24016a"))
    reqHeaders
    reqBody
    "project"
    [("uuid", "f08ead5f-746d-411b-aee6-77ea3d24016a")]

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
runProjectMigrations requestContext = do
  runInContextIO U.runMigration requestContext
  runInContextIO TML.runMigration requestContext
  runInContextIO PRJ.runMigration requestContext
  runInContextIO (traverse_ insertPackageEvent germanyKmPackageEvents) requestContext
  runInContextIO (traverse_ insertPackageEvent germanyKmPackagePrefillEvents) requestContext

newItemUuid :: ProjectPrefillDTO -> U.UUID
newItemUuid dto =
  case fmap (.value) dto.changes of
    Just (ItemListReply (itemUuid : _)) : _ -> itemUuid
    _ -> U.nil
