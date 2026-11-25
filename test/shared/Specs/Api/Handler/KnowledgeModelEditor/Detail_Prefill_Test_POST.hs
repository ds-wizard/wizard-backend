module Specs.Api.Handler.KnowledgeModelEditor.Detail_Prefill_Test_POST (
  detail_prefill_test_POST,
) where

import Data.Aeson (encode)
import qualified Data.ByteString.Char8 as BS
import Data.Foldable (traverse_)
import qualified Data.List as L
import qualified Data.UUID as U
import Network.HTTP.Types
import Network.Wai (Application)
import Test.Hspec
import Test.Hspec.Wai hiding (shouldRespondWith)
import Test.Hspec.Wai.Matcher

import Shared.Api.Resource.Error.ErrorJM ()
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestRequestDTO
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestRequestJM ()
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestResultDTO
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestResultJM ()
import Shared.Constant.Project
import Shared.Database.DAO.KnowledgeModel.KnowledgeModelEditorEventDAO
import Shared.Database.Migration.Development.KnowledgeModel.Data.Editor.KnowledgeModelEditorPrefills
import Shared.Database.Migration.Development.KnowledgeModel.Data.Editor.KnowledgeModelEditors
import Shared.Database.Migration.Development.KnowledgeModel.Data.Questions
import qualified Shared.Database.Migration.Development.KnowledgeModel.KnowledgeModelEditorMigration as KnowledgeModelEditor
import qualified Shared.Database.Migration.Development.KnowledgeModel.KnowledgeModelPackageMigration as KnowledgeModelPackage
import Shared.Localization.Messages.KnowledgeModel.Public
import Shared.Localization.Messages.WizardPublic
import Shared.Model.Error.Error
import Shared.Model.KnowledgeModel.Editor.KnowledgeModelEditorList
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.Localization.LocaleRecord
import Shared.Model.Project.ProjectReply
import Shared.Model.User.RolePermission
import Shared.Util.Uuid
import WizardServer.Model.Context.RequestContext

import SharedTest.Specs.Api.Common
import Specs.Api.Handler.Common
import Specs.Common

-- ------------------------------------------------------------------------
-- POST /api/knowledge-model-editors/{uuid}/prefill/test
-- ------------------------------------------------------------------------
detail_prefill_test_POST :: RequestContext -> SpecWith ((), Application)
detail_prefill_test_POST requestContext =
  describe "POST /api/knowledge-model-editors/{uuid}/prefill/test" $ do
    test_200 requestContext
    test_400 requestContext
    test_401 requestContext
    test_403 requestContext
    test_404 requestContext

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
reqMethod = methodPost

reqUrlT editorUuid = BS.pack $ "/api/knowledge-model-editors/" ++ U.toString editorUuid ++ "/prefill/test"

reqUrl = reqUrlT amsterdamKnowledgeModelEditorList.uuid

reqHeaders = [reqAuthHeader, reqCtHeader]

reqDto = amsterdamPrefillTest

reqBody = encode reqDto

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_200 requestContext = do
  create_test_200 "HTTP 200 OK for a value question" requestContext reqDto amsterdamPrefillTestResult
  create_test_200 "HTTP 200 OK for an options question" requestContext amsterdamOptionsPrefillTest amsterdamOptionsPrefillTestResult
  create_test_200 "HTTP 200 OK with a warning if the output isn't an answer" requestContext amsterdamUnknownAnswerPrefillTest amsterdamUnknownAnswerPrefillTestResult
  it "HTTP 200 OK for a list question (a new item per element)" $
    -- GIVEN: Prepare request
    do
      let reqBody = encode amsterdamListPrefillTest
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeaderPlain : resCorsHeadersPlain
      -- AND: Run migrations
      runPrefillTestMigrations requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let (status, headers, resDto) = destructResponse response :: (Int, ResponseHeaders, KnowledgeModelEditorPrefillTestResultDTO)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      liftIO $ resDto.output `shouldBe` Just "[\"Alice\", \"Bob\"]"
      liftIO $ fmap distinctItemCount resDto.value `shouldBe` Just 2
      liftIO $ resDto.warnings `shouldBe` []
  it "HTTP 200 OK with a warning if a list has more elements than the limit of new items" $
    -- GIVEN: Prepare request
    do
      let reqBody = encode amsterdamTooManyItemsPrefillTest
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeaderPlain : resCorsHeadersPlain
      -- AND: Run migrations
      runPrefillTestMigrations requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let (status, headers, resDto) = destructResponse response :: (Int, ResponseHeaders, KnowledgeModelEditorPrefillTestResultDTO)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      liftIO $ fmap distinctItemCount resDto.value `shouldBe` Just projectEventBatchLimit
      liftIO $ resDto.warnings `shouldBe` [_WARNING_PREFILL__TOO_MANY_ITEMS projectEventBatchLimit]
  it "HTTP 200 OK without an output if the template fails" $
    -- GIVEN: Prepare request
    do
      let reqBody = encode amsterdamFailingPrefillTest
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeaderPlain : resCorsHeadersPlain
      -- AND: Run migrations
      runPrefillTestMigrations requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let (status, headers, resDto) = destructResponse response :: (Int, ResponseHeaders, KnowledgeModelEditorPrefillTestResultDTO)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      liftIO $ resDto.output `shouldBe` Nothing
      liftIO $ resDto.value `shouldBe` Nothing
      liftIO $ fmap (.code) resDto.warnings `shouldBe` [(_WARNING_PREFILL__TEMPLATE_FAILED "").code]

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
      runPrefillTestMigrations requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_400 requestContext = do
  createInvalidJsonTest reqMethod reqUrl "questionUuid"
  create_test_400 "HTTP 400 BAD REQUEST if the question doesn't exist" requestContext (u' "0bdf6c62-1e52-4d3f-9a6e-8a2f4c7b5d10") _ERROR_VALIDATION__QUESTION_ABSENCE
  create_test_400 "HTTP 400 BAD REQUEST if the question is an item select question" requestContext question13.uuid _ERROR_VALIDATION__KM_EVENT_PREFILL_UNSUPPORTED_TARGET
  create_test_400 "HTTP 400 BAD REQUEST if the question is a file question" requestContext question14.uuid _ERROR_VALIDATION__KM_EVENT_PREFILL_UNSUPPORTED_TARGET

create_test_400 title requestContext questionUuid reason =
  it title $
    -- GIVEN: Prepare request
    do
      let reqBody = encode (reqDto {questionUuid = questionUuid} :: KnowledgeModelEditorPrefillTestRequestDTO)
      -- AND: Prepare expectation
      let expStatus = 400
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = UserError reason
      let expBody = encode expDto
      -- AND: Run migrations
      runPrefillTestMigrations requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_401 requestContext = createAuthTest reqMethod reqUrl [reqCtHeader] reqBody

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_403 requestContext = createNoPermissionTest requestContext reqMethod reqUrl [reqCtHeader] reqBody _KNOWLEDGE_MODEL_EDITORS_USE_ROLE_PERMISSION

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_404 requestContext =
  createNotFoundTest'
    reqMethod
    (reqUrlT (u' "3a8e2d71-6c4b-4f0e-9d15-7b2a9c8e1f46"))
    reqHeaders
    reqBody
    "knowledge_model_editor"
    [("uuid", "3a8e2d71-6c4b-4f0e-9d15-7b2a9c8e1f46")]

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
runPrefillTestMigrations requestContext = do
  runInContextIO KnowledgeModelPackage.runMigration requestContext
  runInContextIO KnowledgeModelEditor.runMigration requestContext
  runInContextIO (traverse_ insertKnowledgeModelEvent amsterdamPrefillTestEvents) requestContext

distinctItemCount :: ReplyValue -> Int
distinctItemCount (ItemListReply itemUuids) = length (L.nub itemUuids)
distinctItemCount _ = 0
