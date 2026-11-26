module Specs.Api.Handler.ProjectInvitation.Common where

import Data.Maybe (isJust)
import Test.Hspec
import Test.Hspec.Wai hiding (shouldRespondWith)

import Shared.Database.DAO.Package.KnowledgeModelPackageDAO
import Shared.Database.DAO.Project.Invitation.ProjectInvitationDAO
import Shared.Database.DAO.Project.ProjectDAO
import Shared.Database.DAO.Workspace.WorkspaceMembershipDAO
import qualified Shared.Database.Migration.Development.DocumentTemplate.DocumentTemplateMigration as TML
import Shared.Database.Migration.Development.KnowledgeModel.Data.Package.KnowledgeModelPackages
import Shared.Database.Migration.Development.Project.Data.ProjectInvitations
import Shared.Database.Migration.Development.Project.Data.Projects
import qualified Shared.Database.Migration.Development.Project.ProjectMigration as PRJ
import qualified Shared.Database.Migration.Development.User.UserMigration as U
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Project
import Shared.Util.Date
import Shared.Util.Uuid

import Specs.Api.Handler.Common
import Specs.Api.Handler.Workspace.Common
import Specs.Common

-- --------------------------------
-- FIXTURES
-- --------------------------------
runInvitationMigrations requestContext invitation = do
  runInContextIO U.runMigration requestContext
  runInContextIO TML.runMigration requestContext
  runInContextIO PRJ.runMigration requestContext
  runInContextIO (insertProjectInvitation invitation) requestContext

runSecondWorkspaceInvitationMigrations requestContext = do
  runInContextIO U.runMigration requestContext
  runInContextIO TML.runMigration requestContext
  runInContextIO PRJ.runMigration requestContext
  runInContextIO (insertPackage amsterdamKmPackage) requestContext
  runInContextIO (insertProject project14) requestContext
  insertSecondWorkspace requestContext
  runInContextIO (insertProject project16) requestContext
  runInContextIO (insertProjectInvitation project16Invitation) requestContext

project16Invitation :: ProjectInvitation
project16Invitation =
  project1Invitation
    { uuid = u' "8e2f4a6c-1b3d-4e5f-9a7b-2c4d6e8f0a1b"
    , projectUuid = project16.uuid
    , hash = "Wb6tPq3Rx9KmZc2LvNd8Hf5Ys1Gj7Ae4"
    }

expiredProject1Invitation :: ProjectInvitation
expiredProject1Invitation = project1Invitation {expiresAt = dt' 2020 1 15, createdAt = dt' 2020 1 1, updatedAt = dt' 2020 1 1}

-- --------------------------------
-- ASSERTS
-- --------------------------------
assertProjectPermsInDB requestContext project expPerms = do
  projectFromDb <- getOneFromDB (findProjectByUuid project.uuid) requestContext
  liftIO $ projectFromDb.permissions `shouldMatchList` expPerms

assertProjectInvitationAbsentInDB requestContext invitation = do
  mInvitation <- getOneFromDB (findProjectInvitationByHash' invitation.hash) requestContext
  liftIO $ mInvitation `shouldBe` Nothing

assertProjectInvitationPresentInDB requestContext invitation = do
  mInvitation <- getOneFromDB (findProjectInvitationByHash' invitation.hash) requestContext
  liftIO $ mInvitation `shouldBe` Just invitation

assertWorkspaceMemberInDB requestContext workspaceUuid userUuid = do
  mMembership <- getOneFromDB (findWorkspaceMembership' workspaceUuid userUuid) requestContext
  liftIO $ isJust mMembership `shouldBe` True
