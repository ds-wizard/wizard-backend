module Specs.Api.Handler.Document.Detail_Download_GET (
  detail_download_GET,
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
import Shared.Api.Resource.TemporaryFile.TemporaryFileDTO
import Shared.Api.Resource.TemporaryFile.TemporaryFileJM ()
import Shared.Database.DAO.Document.DocumentDAO
import Shared.Database.Migration.Development.Document.Data.Documents
import Shared.Database.Migration.Development.Document.DocumentMigration as DOC_Migration
import qualified Shared.Database.Migration.Development.DocumentTemplate.DocumentTemplateMigration as TML_Migration
import qualified Shared.Database.Migration.Development.Project.ProjectMigration as PRJ_Migration
import qualified Shared.Database.Migration.Development.User.UserMigration as U_Migration
import Shared.Localization.Messages.Public
import Shared.Localization.Messages.WizardPublic
import Shared.Model.Document.Document
import Shared.Model.Error.Error
import WizardServer.Model.Context.RequestContext

import SharedTest.Specs.Api.Common
import Specs.Api.Handler.Common
import Specs.Common

-- ------------------------------------------------------------------------
-- GET /api/documents/{docUuid}/download
-- ------------------------------------------------------------------------
detail_download_GET :: RequestContext -> SpecWith ((), Application)
detail_download_GET requestContext =
  describe "GET /api/documents/{docUuid}/download" $ do
    test_200 requestContext
    test_400 requestContext
    test_403 requestContext
    test_404 requestContext

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
reqMethod = methodGet

reqUrl = "/api/documents/264ca352-1a99-4ffd-860e-32aee9a98428/download"

reqHeadersT authHeader = [authHeader]

reqBody = ""

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_200 requestContext =
  it "HTTP 200 OK" $
    -- GIVEN: Prepare request
    do
      let reqHeaders = reqHeadersT reqAuthHeader
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeaderPlain : resCorsHeadersPlain
      -- AND: Run migrations
      runDocumentMigrations requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let (status, headers, resDto) = destructResponse response :: (Int, ResponseHeaders, TemporaryFileDTO)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      liftIO $ resDto.contentType `shouldBe` "text/plain"

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_400 requestContext = do
  create_test_400 "HTTP 400 BAD REQUEST if the document is queued" requestContext doc6
  create_test_400 "HTTP 400 BAD REQUEST if the document is in progress" requestContext doc5
  create_test_400 "HTTP 400 BAD REQUEST if the document generation failed" requestContext doc4

create_test_400 title requestContext doc =
  it title $
    -- GIVEN: Prepare request
    do
      let reqUrl = BS.pack $ "/api/documents/" ++ U.toString doc.uuid ++ "/download"
      let reqHeaders = reqHeadersT reqAuthHeader
      -- AND: Prepare expectation
      let expStatus = 400
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = UserError _ERROR_SERVICE_DOCUMENT__NOT_DONE
      let expBody = encode expDto
      -- AND: Run migrations
      runDocumentMigrations requestContext
      runInContextIO (insertDocument doc) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_403 requestContext = do
  create_test_403 "HTTP 403 FORBIDDEN (Non-Owner, Private)" requestContext doc1
  create_test_403 "HTTP 403 FORBIDDEN (Non-Owner, Private, Queued)" requestContext doc6

create_test_403 title requestContext doc =
  it title $
    -- GIVEN: Prepare request
    do
      let reqUrl = BS.pack $ "/api/documents/" ++ U.toString doc.uuid ++ "/download"
      let reqHeaders = reqHeadersT reqNonAdminAuthHeader
      -- AND: Prepare expectation
      let expStatus = 403
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = ForbiddenError (_ERROR_VALIDATION__FORBIDDEN "View Project")
      let expBody = encode expDto
      -- AND: Run migrations
      runDocumentMigrations requestContext
      runInContextIO (insertDocument doc6) requestContext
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
    "/api/documents/dc9fe65f-748b-47ec-b30c-d255bbac64a0/download"
    (reqHeadersT reqAuthHeader)
    reqBody
    "document"
    [("uuid", "dc9fe65f-748b-47ec-b30c-d255bbac64a0")]

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
runDocumentMigrations requestContext = do
  runInContextIO U_Migration.runMigration requestContext
  runInContextIO TML_Migration.runMigration requestContext
  runInContextIO PRJ_Migration.runMigration requestContext
  runInContextIO DOC_Migration.runMigration requestContext
