module Specs.Api.Handler.ProjectInvitation.Detail_GET (
  detail_GET,
) where

import Data.Aeson (encode)
import qualified Data.ByteString.Char8 as BS
import Network.HTTP.Types
import Network.Wai (Application)
import Test.Hspec
import Test.Hspec.Wai hiding (shouldRespondWith)
import Test.Hspec.Wai.Matcher

import Shared.Api.Resource.Error.ErrorJM ()
import Shared.Api.Resource.Project.Invitation.ProjectInvitationInfoDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationInfoJM ()
import Shared.Database.Migration.Development.Project.Data.ProjectInvitations
import Shared.Database.Migration.Development.Project.Data.Projects
import Shared.Database.Migration.Development.User.Data.WizardUsers
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Invitation.ProjectInvitationState
import Shared.Service.Project.Invitation.ProjectInvitationMapper
import WizardServer.Model.Context.RequestContext

import SharedTest.Specs.Api.Common
import Specs.Api.Handler.Project.Common (updateInvitationsEnabled)
import Specs.Api.Handler.ProjectInvitation.Common

-- ------------------------------------------------------------------------
-- GET /api/project-invitations/{hash}
-- ------------------------------------------------------------------------
detail_GET :: RequestContext -> SpecWith ((), Application)
detail_GET requestContext =
  describe "GET /api/project-invitations/{hash}" $ do
    test_200 requestContext
    test_404 requestContext

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
reqMethod = methodGet

reqUrlT hash = BS.pack $ "/api/project-invitations/" ++ hash

reqUrl = reqUrlT project1Invitation.hash

reqHeaders = []

reqBody = ""

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_200 requestContext = do
  create_test_200 "HTTP 200 OK" requestContext project1Invitation ValidProjectInvitationState (return ())
  create_test_200 "HTTP 200 OK if the invitation has expired" requestContext expiredProject1Invitation ExpiredProjectInvitationState (return ())
  create_test_200
    "HTTP 200 OK if invitations are disabled"
    requestContext
    project1Invitation
    DisabledProjectInvitationState
    (updateInvitationsEnabled requestContext False)

create_test_200 title requestContext invitation expState prepare =
  it title $
    -- GIVEN: Prepare expectation
    do
      let expStatus = 200
      let expHeaders = resCtHeader : resCorsHeaders
      let expDto = toInfoDTO project1 invitation (Just userAlbert) expState
      let expBody = encode expDto
      -- AND: Run migrations
      runInvitationMigrations requestContext invitation
      prepare
      -- WHEN: Call API
      response <- request reqMethod reqUrl reqHeaders reqBody
      -- THEN: Compare response with expectation
      let responseMatcher =
            ResponseMatcher {matchHeaders = expHeaders, matchStatus = expStatus, matchBody = bodyEquals expBody}
      response `shouldRespondWith` responseMatcher
      liftIO $ expDto.maskedEmail `shouldBe` "j***@example.com"

-- ----------------------------------------------------
-- ----------------------------------------------------
-- ----------------------------------------------------
test_404 requestContext =
  createNotFoundTest'
    reqMethod
    (reqUrlT "unknownHash")
    reqHeaders
    reqBody
    "project_invitation"
    [("hash", "unknownHash")]
