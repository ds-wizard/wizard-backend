module Specs.Service.Project.Prefill.PrefillScopeSpec where

import qualified Data.UUID as U
import Test.Hspec hiding (shouldBe)
import Test.Hspec.Expectations.Pretty

import Shared.Database.Migration.Development.KnowledgeModel.Data.Chapters
import Shared.Database.Migration.Development.KnowledgeModel.Data.Event.KnowledgeModelEvents
import Shared.Database.Migration.Development.KnowledgeModel.Data.Event.KnowledgeModelPrefillEvents
import Shared.Database.Migration.Development.KnowledgeModel.Data.Package.KnowledgeModelPackages
import Shared.Database.Migration.Development.KnowledgeModel.Data.Questions
import Shared.Database.Migration.Development.KnowledgeModel.Data.Tags
import Shared.Database.Migration.Development.Project.Data.ProjectReplies
import Shared.Model.KnowledgeModel.Event.KnowledgeModelEvent
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.Project.ProjectUtil
import Shared.Service.KnowledgeModel.KnowledgeModelFilter
import Shared.Service.Project.Prefill.PrefillScope
import Shared.Util.Uuid

import Specs.Service.Project.Prefill.Common

prefillScopeSpec =
  describe "PrefillScope" $ do
    describe "originatingSourcePath" $ do
      createTest "a chapter-level target" prefillKnowledgeModel lockedValuePath (Just chapterSourceQuestionPath)
      createTest "an editable target" prefillKnowledgeModel editableOptionsPath (Just chapterSourceQuestionPath)
      createTest "a follow-up" prefillKnowledgeModel lockedFollowUpPath (Just chapterSourceQuestionPath)
      createTest "a list target" prefillKnowledgeModel lockedListPath (Just listSourceQuestionPath)
      createTest "an item question sourced from its list" prefillKnowledgeModel lockedListItemPath (Just listSourceQuestionPath)
      createTest "an item-level target" prefillKnowledgeModel lockedItemValuePath (Just itemSourceQuestionPath)
      createTest "a question without prefill" prefillKnowledgeModel (fst rQ3) Nothing
      createTest
        "a source filtered out by the question tags"
        (filterKnowledgeModel [tagDataScience.uuid] prefillKnowledgeModel)
        lockedValuePath
        Nothing
      createTest
        "a source converted to a value question"
        (compileWith (germanyEvents ++ prefillEvents ++ [e_km1_ch3_q9_type {parentUuid = chapter1.uuid, entityUuid = chapterSourceQuestionUuid}]))
        lockedValuePath
        Nothing
      createTest
        "a list source without prefill"
        (withPrefills [(question4.uuid, Nothing)] prefillKnowledgeModel)
        lockedListItemPath
        Nothing
      createTest
        "a source outside the list item of the target"
        (withPrefills [(q4_it1_question6.uuid, Just (lockedPrefillFrom listSourceQuestionUuid))] prefillKnowledgeModel)
        lockedListItemPath
        Nothing
    describe "findPrefillTargets" $ do
      createTargetsTest
        "the neighbors and the follow-ups of every answer"
        prefillKnowledgeModel
        chapterSourceQuestionPath
        chapterSourceQuestionUuid
        [lockedValuePath, editableOptionsPath, lockedFollowUpPath]
      createTargetsTest "a list without its existing items" prefillKnowledgeModel listSourceQuestionPath listSourceQuestionUuid [lockedListPath]
      createTargetsTest "the list item of the source only" prefillKnowledgeModel itemSourceQuestionPath itemSourceQuestionUuid [lockedItemValuePath]
      createTargetsTest
        "no Item select and File targets"
        (withPrefills [(questionUuid, Just (editablePrefillFrom question9.uuid)) | questionUuid <- [question11.uuid, question13.uuid, question14.uuid]] prefillKnowledgeModel)
        (fst rQ9)
        question9.uuid
        [createReplyKey [chapter3.uuid, question11.uuid]]
      createTargetsTest "a source without dependents" prefillKnowledgeModel (fst rQ9) question9.uuid []
      createTargetsTest "a path outside the knowledge model" prefillKnowledgeModel "not-a-path" chapterSourceQuestionUuid []
    describe "findItemTargets" $
      it "the item-template questions sourced from the list" $
        -- GIVEN:
        do
          let itemUuid = u' "6a3d1f85-7c2b-4e9d-8f14-3b5c7d9e1a01"
          -- WHEN:
          let targets = findItemTargets prefillKnowledgeModel lockedListPath itemUuid question4
          -- THEN:
          fmap fst targets `shouldBe` [createReplyKey [chapter2.uuid, question4.uuid, itemUuid, q4_it1_question6.uuid]]

createTargetsTest :: String -> KnowledgeModel -> String -> U.UUID -> [String] -> SpecWith ()
createTargetsTest title km sourcePath sourceUuid expPaths =
  it title $
    -- WHEN:
    do
      let targets = findPrefillTargets km sourcePath sourceUuid
      -- THEN:
      fmap fst targets `shouldBe` expPaths

createTest :: String -> KnowledgeModel -> String -> Maybe String -> SpecWith ()
createTest title km path expSourcePath =
  it title $
    -- WHEN:
    do
      let sourcePath = originatingSourcePath km path
      -- THEN:
      sourcePath `shouldBe` expSourcePath
