module Specs.Api.Handler.DocumentTemplateDraft.Detail_PUT (
  detail_PUT,
) where

import Data.Aeson (encode)
import qualified Data.ByteString.Char8 as BS
import Data.Foldable (traverse_)
import qualified Data.UUID as U
import Network.HTTP.Types
import Network.Wai (Application)
import Test.Hspec
import Test.Hspec.Wai hiding (shouldRespondWith)
import Test.Hspec.Wai.Matcher

import Shared.Api.Resource.DocumentTemplate.DocumentTemplateChangeJM ()
import Shared.Api.Resource.DocumentTemplate.Draft.DocumentTemplateDraftChangeDTO
import Shared.Api.Resource.DocumentTemplate.Draft.DocumentTemplateDraftDetailJM ()
import Shared.Api.Resource.Error.ErrorJM ()
import Shared.Constant.DocumentTemplate
import Shared.Database.DAO.DocumentTemplate.DocumentTemplateDAO
import Shared.Database.DAO.DocumentTemplate.DocumentTemplateDraftDataDAO
import Shared.Database.DAO.Package.KnowledgeModelPackageDAO
import Shared.Database.DAO.Package.KnowledgeModelPackageEventDAO
import Shared.Database.DAO.Project.ProjectDAO
import Shared.Database.Migration.Development.DocumentTemplate.Data.DocumentTemplateDrafts
import Shared.Database.Migration.Development.DocumentTemplate.Data.DocumentTemplates
import qualified Shared.Database.Migration.Development.DocumentTemplate.DocumentTemplateMigration as DT_Migration
import Shared.Database.Migration.Development.KnowledgeModel.Data.Package.KnowledgeModelPackages
import Shared.Database.Migration.Development.Project.Data.Projects
import Shared.Localization.Messages.KnowledgeModel.Public
import Shared.Model.Common.SemVer2Tuple
import Shared.Model.DocumentTemplate.DocumentTemplate
import Shared.Model.DocumentTemplate.DocumentTemplateDraftDetail
import Shared.Model.Error.Error
import Shared.Util.Uuid
import WizardServer.Model.Context.RequestContext

import SharedTest.Specs.Api.Common
import Specs.Api.Handler.Common
import Specs.Api.Handler.DocumentTemplate.Common
import Specs.Common

-- ------------------------------------------------------------------------
-- PUT /api/document-template-drafts/{uuid}
-- ------------------------------------------------------------------------
detail_PUT :: RequestContext -> SpecWith ((), Application)
detail_PUT requestContext =
  describe "PUT /api/document-template-drafts/{uuid}" $ do
    test_200 requestContext
    test_200_metamodel requestContext
    test_400 requestContext
    test_401 requestContext
    test_403 requestContext
    test_404 requestContext

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
reqMethod = methodPut

reqUrl = BS.pack $ "/api/document-template-drafts/" ++ U.toString wizardDocumentTemplateDraft.uuid

reqHeaders = [reqCtHeader, reqAuthHeader]

reqDto = wizardDocumentTemplateDraftChangeDTO

reqBodyT = encode

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_200 requestContext = do
  create_test_200
    "HTTP 200 OK (change name)"
    requestContext
    (wizardDocumentTemplateDraftChangeDTO {name = "Some edited name"} :: DocumentTemplateDraftChangeDTO)
    (wizardDocumentTemplateDraft {name = "Some edited name"} :: DocumentTemplate)
  create_test_200
    "HTTP 200 OK (publish)"
    requestContext
    (wizardDocumentTemplateDraftChangeDTO {phase = ReleasedDocumentTemplatePhase} :: DocumentTemplateDraftChangeDTO)
    (wizardDocumentTemplateDraft {phase = ReleasedDocumentTemplatePhase} :: DocumentTemplate)
  create_test_200
    "HTTP 200 OK (publish)"
    requestContext
    (wizardDocumentTemplateDraftChangeDTO {version = "3.0.0"} :: DocumentTemplateDraftChangeDTO)
    (wizardDocumentTemplateDraft {version = "3.0.0"} :: DocumentTemplate)
  test_200_older_major requestContext
  test_200_older_minor requestContext

create_test_200 title requestContext reqDto expDto =
  it title $
    do
      -- GIVEN: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeaderPlain : resCorsHeadersPlain
      -- AND: Run migrations
      runInContextIO DT_Migration.runMigration requestContext
      runInContextIO (insertPackage germanyKmPackage) requestContext
      runInContextIO (traverse_ insertPackageEvent germanyKmPackageEvents) requestContext
      runInContextIO (insertProject project1) requestContext
      runInContextIO (insertDraftData wizardDocumentTemplateDraftData) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders (reqBodyT reqDto)
      -- THEN: Compare response with expectation
      result <- destructResponse' response
      let (status, headers, resDto) = result :: (Int, ResponseHeaders, DocumentTemplateDraftDetail)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      compareTemplateDtos resDto expDto
      -- AND: Find result in DB and compare with expectation state
      assertExistenceOfDocumentTemplateInDB requestContext wizardDocumentTemplateDeprecated

test_200_older_major requestContext =
  it "HTTP 200 OK (publish a version of an older major)" $
    do
      -- GIVEN: Prepare request
      let reqDto = wizardDocumentTemplateDraftChangeDTO {phase = ReleasedDocumentTemplatePhase} :: DocumentTemplateDraftChangeDTO
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeaderPlain : resCorsHeadersPlain
      let expDto = wizardDocumentTemplateDraft {phase = ReleasedDocumentTemplatePhase} :: DocumentTemplate
      -- AND: Run migrations
      runInContextIO DT_Migration.runMigration requestContext
      runInContextIO (insertDocumentTemplate newerMajorDocumentTemplate) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders (reqBodyT reqDto)
      -- THEN: Compare response with expectation
      result <- destructResponse' response
      let (status, headers, resDto) = result :: (Int, ResponseHeaders, DocumentTemplateDraftDetail)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      compareTemplateDtos resDto expDto

newerMajorDocumentTemplate =
  wizardDocumentTemplate {uuid = u' "8e2a5b1c-3f4d-4c6e-9a7b-0d1e2f3a4b5c", version = "3.0.0"} :: DocumentTemplate

test_200_older_minor requestContext =
  it "HTTP 200 OK (publish a patch of an older minor)" $
    do
      -- GIVEN: Prepare request
      let reqDto = wizardDocumentTemplateDraftChangeDTO {version = "1.2.1", phase = ReleasedDocumentTemplatePhase} :: DocumentTemplateDraftChangeDTO
      -- AND: Prepare expectation
      let expStatus = 200
      let expHeaders = resCtHeaderPlain : resCorsHeadersPlain
      let expDto = wizardDocumentTemplateDraft {version = "1.2.1", phase = ReleasedDocumentTemplatePhase} :: DocumentTemplate
      -- AND: Run migrations
      runInContextIO DT_Migration.runMigration requestContext
      runInContextIO (insertDocumentTemplate (releasedDocumentTemplate "1.2.0" "1b4c6d2e-5f7a-4b8c-9d0e-1f2a3b4c5d6e")) requestContext
      runInContextIO (insertDocumentTemplate sameMajorDocumentTemplate) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders (reqBodyT reqDto)
      -- THEN: Compare response with expectation
      result <- destructResponse' response
      let (status, headers, resDto) = result :: (Int, ResponseHeaders, DocumentTemplateDraftDetail)
      assertResStatus status expStatus
      assertResHeaders headers expHeaders
      compareTemplateDtos resDto expDto

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_200_metamodel requestContext = do
  create_test_200_metamodel
    "HTTP 200 OK if a draft of an older minor metamodel version is published"
    requestContext
    (SemVer2Tuple documentTemplateMetamodelVersion.major 0)
    documentTemplateMetamodelVersion
  create_test_200_metamodel
    "HTTP 200 OK if a draft of another major metamodel version is published"
    requestContext
    (SemVer2Tuple (documentTemplateMetamodelVersion.major - 1) 0)
    (SemVer2Tuple (documentTemplateMetamodelVersion.major - 1) 0)

create_test_200_metamodel title requestContext draftMetamodelVersion expMetamodelVersion =
  it title $
    do
      -- GIVEN: Prepare request
      let reqDto = wizardDocumentTemplateDraftChangeDTO {phase = ReleasedDocumentTemplatePhase} :: DocumentTemplateDraftChangeDTO
      -- AND: Prepare expectation
      let expStatus = 200
      -- AND: Run migrations
      runInContextIO DT_Migration.runMigration requestContext
      runInContextIO (updateDocumentTemplateById (wizardDocumentTemplateDraft {metamodelVersion = draftMetamodelVersion} :: DocumentTemplate)) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders (reqBodyT reqDto)
      -- THEN: Compare response with expectation
      result <- destructResponse' response
      let (status, _, _) = result :: (Int, ResponseHeaders, DocumentTemplateDraftDetail)
      assertResStatus status expStatus
      -- AND: Compare state in DB with expectation
      templateFromDb <- getOneFromDB (findDocumentTemplateByUuid wizardDocumentTemplateDraft.uuid) requestContext
      liftIO $ templateFromDb.metamodelVersion `shouldBe` expMetamodelVersion

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_400 requestContext = do
  create_test_400
    "HTTP 400 BAD REQUEST when released version is not higher than the previous one of the same major"
    requestContext
    "1.2.0"
    [sameMajorDocumentTemplate]
  create_test_400
    "HTTP 400 BAD REQUEST when released patch is not higher than the previous one of the same minor"
    requestContext
    "1.2.1"
    [releasedDocumentTemplate "1.2.2" "1b4c6d2e-5f7a-4b8c-9d0e-1f2a3b4c5d6e", sameMajorDocumentTemplate]

create_test_400 title requestContext version templates =
  it title $
    do
      -- GIVEN: Prepare request
      let reqDto = wizardDocumentTemplateDraftChangeDTO {version = version, phase = ReleasedDocumentTemplatePhase} :: DocumentTemplateDraftChangeDTO
      -- AND: Prepare expectation
      let expStatus = 400
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode (UserError _ERROR_SERVICE_PKG__HIGHER_NUMBER_IN_NEW_VERSION)
      -- AND: Run migrations
      runInContextIO DT_Migration.runMigration requestContext
      runInContextIO (traverse_ insertDocumentTemplate templates) requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders (reqBodyT reqDto)
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Find result in DB and compare with expectation state
      assertExistenceOfDocumentTemplateInDB requestContext wizardDocumentTemplateDraft

sameMajorDocumentTemplate = releasedDocumentTemplate "1.5.0" "8e2a5b1c-3f4d-4c6e-9a7b-0d1e2f3a4b5c"

releasedDocumentTemplate version uuid = wizardDocumentTemplate {uuid = u' uuid, version = version} :: DocumentTemplate

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_401 requestContext = createAuthTest reqMethod reqUrl [reqCtHeader] (reqBodyT reqDto)

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_403 requestContext = createNoPermissionTest requestContext reqMethod reqUrl [reqCtHeader] (reqBodyT reqDto) "documentTemplates.useEditor"

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_404 requestContext =
  createNotFoundTest'
    reqMethod
    "/api/document-template-drafts/3db4265e-8ba2-433d-97fb-6cc504866bbd"
    reqHeaders
    (reqBodyT reqDto)
    "document_template"
    [("uuid", "3db4265e-8ba2-433d-97fb-6cc504866bbd"), ("phase", "DraftDocumentTemplatePhase")]
