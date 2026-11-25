module Specs.Service.Project.Compiler.ProjectCompilerServiceSpec where

import qualified Data.Map.Strict as M
import Test.Hspec

import Shared.Database.Migration.Development.Project.Data.ProjectEvents
import Shared.Database.Migration.Development.Project.Data.ProjectLabels
import Shared.Database.Migration.Development.Project.Data.ProjectReplies
import Shared.Database.Migration.Development.Project.Data.Projects
import Shared.Database.Migration.Development.User.Data.WizardUsers
import Shared.Model.Project.Event.ProjectEvent
import Shared.Model.Project.ProjectContent
import Shared.Model.Project.ProjectReply
import Shared.Service.Project.Compiler.ProjectCompilerService
import Shared.Service.Project.Event.ProjectEventMapper

projectCompilerServiceSpec =
  describe "Project Compiler Service" $
    describe "applyEvent" $ do
      it "SetReplyEvent" $
        -- GIVEN:
        do
          let event = toEventList (sre_rQ1Updated' project1Uuid) (Just userAlbert)
          -- WHEN:
          let updatedProjectCtn = applyEvent project1Ctn event
          -- THEN:
          updatedProjectCtn.replies `shouldBe` fRepliesWithUpdated
      it "SetReplyEvent with a provenance" $
        -- GIVEN:
        do
          let event = toEventList (sre_rQ1Prefilled' project1Uuid) (Just userAlbert)
          -- WHEN:
          let updatedProjectCtn = applyEvent project1Ctn event
          -- THEN:
          updatedProjectCtn.replies `shouldBe` uncurry M.insert rQ1Prefilled fReplies
      it "SetReplyEvent without a provenance after a prefilled one" $
        -- GIVEN:
        do
          let prefilledEvent = toEventList (sre_rQ1Prefilled' project1Uuid) (Just userAlbert)
          let event = toEventList (sre_rQ1Updated' project1Uuid) (Just userAlbert)
          -- WHEN:
          let updatedProjectCtn = applyEvent (applyEvent project1Ctn prefilledEvent) event
          -- THEN:
          updatedProjectCtn.replies `shouldBe` fRepliesWithUpdated
      it "ClearReplyEvent" $
        -- GIVEN:
        do
          let event = toEventList (cre_rQ1' project1Uuid) (Just userAlbert)
          -- WHEN:
          let updatedProjectCtn = applyEvent project1Ctn event
          -- THEN:
          updatedProjectCtn.replies `shouldBe` fRepliesWithDeleted
      it "SetPhaseEvent" $
        -- GIVEN:
        do
          let event = toEventList (sphse_2' project1Uuid) (Just userAlbert)
          -- WHEN:
          let updatedProjectCtn = applyEvent project1Ctn event
          -- THEN:
          updatedProjectCtn.phaseUuid `shouldBe` (sphse_2 project1Uuid).phaseUuid
      it "SetLabelsEvent" $
        -- GIVEN:
        do
          let event = toEventList (slble_rQ2' project1Uuid) (Just userAlbert)
          -- WHEN:
          let updatedProjectCtn = applyEvent project1Ctn event
          -- THEN:
          updatedProjectCtn.labels `shouldBe` fLabelsEdited
      it "DeleteItemEvent" $
        -- GIVEN:
        do
          let projectCtn = project1Ctn {labels = M.insert (fst rQ4_it1_q6) [fLabel1] fLabels}
          let event = toEventList (dite_rQ4_it1' project1Uuid) (Just userAlbert)
          -- WHEN:
          let updatedProjectCtn = applyEvent projectCtn event
          -- THEN:
          updatedProjectCtn.replies `shouldBe` fRepliesWithDeletedItem
          updatedProjectCtn.labels `shouldBe` fLabels
      it "DeleteItemEvent with a provenance" $
        -- GIVEN:
        do
          let event = toEventList (DeleteItemEvent' ((dite_rQ4_it1 project1Uuid) {provenance = Just rQ9Provenance} :: DeleteItemEvent)) (Just userAlbert)
          -- WHEN:
          let updatedProjectCtn = applyEvent project1Ctn event
          -- THEN:
          fmap (.provenance) (M.lookup (fst rQ4) updatedProjectCtn.replies) `shouldBe` Just (Just rQ9Provenance)
          fmap (.value) updatedProjectCtn.replies `shouldBe` fmap (.value) fRepliesWithDeletedItem
      it "DeleteItemEvent in a nested list" $
        -- GIVEN:
        do
          let event = toEventList (dite_rQ4_it1_q5_it1' project1Uuid) (Just userAlbert)
          -- WHEN:
          let updatedProjectCtn = applyEvent project1Ctn event
          -- THEN:
          updatedProjectCtn.replies `shouldBe` fRepliesWithDeletedNestedItem
