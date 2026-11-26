module Specs.Api.Handler.Project.Invitation.Detail_Resend_POST (
  detail_resend_POST,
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
import Shared.Constant.Tenant
import Shared.Database.DAO.Project.Invitation.ProjectInvitationDAO
import qualified Shared.Database.Migration.Development.DocumentTemplate.DocumentTemplateMigration as TML
import Shared.Database.Migration.Development.Project.Data.ProjectInvitations
import Shared.Database.Migration.Development.Project.Data.Projects
import qualified Shared.Database.Migration.Development.Project.ProjectMigration as PRJ
import qualified Shared.Database.Migration.Development.User.UserMigration as U
import Shared.Localization.Messages.Project.Public
import Shared.Localization.Messages.Public
import Shared.Model.Error.Error
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Project
import Shared.Service.Project.Invitation.ProjectInvitationService (invitationRateLimit)
import Shared.Util.Uuid
import WizardServer.Model.Context.RequestContext

import SharedTest.Specs.Api.Common
import Specs.Api.Handler.Common
import Specs.Api.Handler.Project.Common
import Specs.Common

-- ------------------------------------------------------------------------
-- POST /api/projects/{projectUuid}/invitations/{invitationUuid}/resend
-- ------------------------------------------------------------------------
detail_resend_POST :: RequestContext -> SpecWith ((), Application)
detail_resend_POST requestContext =
  describe "POST /api/projects/{projectUuid}/invitations/{invitationUuid}/resend" $ do
    test_204 requestContext
    test_400 requestContext
    test_401 requestContext
    test_403 requestContext
    test_404 requestContext

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
reqMethod = methodPost

reqUrlT projectUuid invitationUuid = BS.pack $ "/api/projects/" ++ U.toString projectUuid ++ "/invitations/" ++ U.toString invitationUuid ++ "/resend"

reqUrl = reqUrlT project1.uuid project1Invitation.uuid

reqHeaders = [reqAuthHeader]

reqBody = ""

runResendMigrations requestContext = do
  runInContextIO U.runMigration requestContext
  runInContextIO TML.runMigration requestContext
  runInContextIO PRJ.runMigration requestContext
  runInContextIO (insertProjectInvitation project1Invitation) requestContext

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_204 requestContext =
  it "HTTP 204 NO CONTENT" $
    -- GIVEN: Prepare expectation
    do
      let expStatus = 204
      let expHeaders = resCorsHeaders
      let expBody = ""
      -- AND: Run migrations
      runResendMigrations requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertProjectInvitationRenewedInDB requestContext project1Invitation
      hash <- findProjectInvitationHash requestContext project1.uuid project1Invitation.email
      liftIO $ hash `shouldNotBe` project1Invitation.hash
      assertMailsInDB requestContext [projectInvitationMail project1Invitation.email "Editor" hash]
      assertProjectInvitationSendsInDB requestContext 1

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_400 requestContext = do
  create_test_400
    "HTTP 400 BAD REQUEST if invitations are disabled"
    requestContext
    (UserError _ERROR_SERVICE_PROJECT_INVITATION__DISABLED)
    (updateInvitationsEnabled requestContext False)
  create_test_400
    "HTTP 400 BAD REQUEST if the rate limit is reached"
    requestContext
    (UserError $ _ERROR_SERVICE_PROJECT_INVITATION__RATE_LIMIT invitationRateLimit)
    (insertProjectInvitationSends requestContext invitationRateLimit)

create_test_400 title requestContext expError prepare =
  it title $
    -- GIVEN: Prepare expectation
    do
      let expStatus = 400
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode expError
      -- AND: Run migrations
      runResendMigrations requestContext
      prepare
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertMailsInDB requestContext []

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_401 requestContext = createAuthTest reqMethod reqUrl [] reqBody

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_403 requestContext =
  it "HTTP 403 FORBIDDEN if the user is not an owner of the project" $
    -- GIVEN: Prepare expectation
    do
      let expStatus = 403
      let expHeaders = resCtHeader : resCorsHeaders
      let expBody = encode (ForbiddenError $ _ERROR_VALIDATION__FORBIDDEN "Administrate Project")
      -- AND: Run migrations
      runResendMigrations requestContext
      -- WHEN: Call API
      response <- request reqMethod reqUrl [reqNonAdminAuthHeader] reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      -- AND: Compare state in DB with expectation
      assertMailsInDB requestContext []

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_404 requestContext = do
  createNotFoundTest'
    reqMethod
    (reqUrlT (u' "f08ead5f-746d-411b-aee6-77ea3d24016a") project1Invitation.uuid)
    reqHeaders
    reqBody
    "project"
    [("uuid", "f08ead5f-746d-411b-aee6-77ea3d24016a")]
  create_test_404
    "HTTP 404 NOT FOUND if the invitation doesn't exist"
    requestContext
    (u' "7b3e9c1d-2f4a-4b8c-9d6e-1a2b3c4d5e6f")
    (return ())
  create_test_404
    "HTTP 404 NOT FOUND if the invitation belongs to another project"
    requestContext
    (u' "5c2d8e1f-3a4b-4c6d-8e9f-0a1b2c3d4e5f")
    (runInContextIO (insertProjectInvitation (project1Invitation {uuid = u' "5c2d8e1f-3a4b-4c6d-8e9f-0a1b2c3d4e5f", projectUuid = project2.uuid, hash = "another"} :: ProjectInvitation)) requestContext)

create_test_404 title requestContext invitationUuid prepare =
  it title $
    -- GIVEN: Prepare expectation
    do
      let expStatus = 404
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto =
            NotExistsError $
              _ERROR_DATABASE__ENTITY_NOT_FOUND
                "project_invitation"
                [("tenant_uuid", U.toString defaultTenantUuid), ("project_uuid", U.toString project1.uuid), ("uuid", U.toString invitationUuid)]
      let expBody = encode expDto
      -- AND: Run migrations
      runResendMigrations requestContext
      prepare
      -- WHEN: Call API
      response <- request reqMethod (reqUrlT project1.uuid invitationUuid) reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
