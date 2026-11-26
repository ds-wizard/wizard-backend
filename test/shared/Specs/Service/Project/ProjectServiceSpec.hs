module Specs.Service.Project.ProjectServiceSpec where

import Data.Foldable (traverse_)
import Data.Time
import Test.Hspec

import Shared.Database.DAO.Project.Invitation.ProjectInvitationDAO
import Shared.Database.DAO.Project.Invitation.ProjectInvitationSendDAO
import Shared.Database.DAO.Project.ProjectDAO
import qualified Shared.Database.Migration.Development.DocumentTemplate.DocumentTemplateMigration as TML_Migration
import Shared.Database.Migration.Development.Project.Data.ProjectInvitations
import Shared.Database.Migration.Development.Project.Data.Projects
import qualified Shared.Database.Migration.Development.Project.ProjectMigration as PRJ_Migration
import Shared.Database.Migration.Development.User.Data.WizardUsers
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Project
import Shared.Model.User.User
import Shared.Service.Project.Invitation.ProjectInvitationService (cleanProjectInvitations)
import Shared.Service.Project.ProjectService
import Shared.Util.Uuid

import Specs.Api.Handler.Common
import Specs.Common

projectServiceSpec requestContext =
  describe "Project Service" $ do
    it "cleanProjects works" $
      -- GIVEN:
      do
        runInContextIO TML_Migration.runMigration requestContext
        runInContextIO PRJ_Migration.runMigration requestContext
        assertCountInDB findProjects requestContext 3
        -- WHEN:
        (Right ()) <- runInContext cleanProjects requestContext
        -- THEN:
        assertCountInDB findProjects requestContext 2

    it "cleanProjects keeps a project without ACL whose creator exists" $
      -- GIVEN:
      do
        runInContextIO TML_Migration.runMigration requestContext
        runInContextIO PRJ_Migration.runMigration requestContext
        runInContextIO (insertProject projectWithoutAclCreatedByAlbert) requestContext
        assertCountInDB findProjects requestContext 4
        -- WHEN:
        (Right ()) <- runInContext cleanProjects requestContext
        -- THEN:
        (Right projects) <- runInContext findProjects requestContext
        fmap (.uuid) projects `shouldContain` [projectWithoutAclCreatedByAlbert.uuid]
        fmap (.uuid) projects `shouldNotContain` [project3.uuid]

    it "cleanProjectInvitations deletes invitations expired over 30 days ago and sends older than 24 hours" $
      -- GIVEN:
      do
        now <- getCurrentTime
        let recentlyExpired = project1Invitation {uuid = u' "6c2e8a4f-3b1d-4f7a-9e5c-1d3b5f7a9c2e", email = "recent@example.com", hash = "Tc4mHx9Lq2RvBn7Kw3Zp8Ys1Dj6Fg5Ea", expiresAt = addUTCTime (negate (10 * nominalDay)) now} :: ProjectInvitation
        let longExpired = project1Invitation {uuid = u' "7d3f9b5a-4c2e-4a8b-8f6d-2e4c6a8b0d3f", email = "old@example.com", hash = "Uf5nJy1Mr3SwCo8Lx4Aq9Zt2Ek7Gh6Fb", expiresAt = addUTCTime (negate (31 * nominalDay)) now} :: ProjectInvitation
        runInContextIO TML_Migration.runMigration requestContext
        runInContextIO PRJ_Migration.runMigration requestContext
        traverse_ (\invitation -> runInContextIO (insertProjectInvitation invitation) requestContext) [project1Invitation, recentlyExpired, longExpired]
        runInContextIO (insertProjectInvitationSend userAlbert.uuid (addUTCTime (negate (2 * nominalDay)) now)) requestContext
        runInContextIO (insertProjectInvitationSend userAlbert.uuid (addUTCTime (-3600) now)) requestContext
        -- WHEN:
        (Right ()) <- runInContext cleanProjectInvitations requestContext
        -- THEN:
        (Right invitations) <- runInContext (findProjectInvitationsByProjectUuid project1.uuid) requestContext
        fmap (.uuid) invitations `shouldMatchList` [project1Invitation.uuid, recentlyExpired.uuid]
        (Right sendCount) <- runInContext (countProjectInvitationSendsSince userAlbert.uuid (addUTCTime (negate (7 * nominalDay)) now)) requestContext
        sendCount `shouldBe` 1

projectWithoutAclCreatedByAlbert :: Project
projectWithoutAclCreatedByAlbert = project3 {uuid = u' "b3c1d2e4-5f60-4a7b-8c9d-0e1f2a3b4c5d", creatorUuid = Just userAlbert.uuid} :: Project
