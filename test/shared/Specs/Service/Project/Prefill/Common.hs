module Specs.Service.Project.Prefill.Common where

import qualified Data.Map.Strict as M
import qualified Data.UUID as U

import Shared.Database.Migration.Development.KnowledgeModel.Data.Event.KnowledgeModelPrefillEvents
import Shared.Database.Migration.Development.KnowledgeModel.Data.Package.KnowledgeModelPackages
import Shared.Database.Migration.Development.Project.Data.ProjectReplies
import Shared.Model.KnowledgeModel.Event.KnowledgeModelEvent
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.KnowledgeModel.KnowledgeModelLenses
import Shared.Service.KnowledgeModel.Compiler.Compiler

-- --------------------------------
-- FIXTURES
-- --------------------------------
prefillKnowledgeModel :: KnowledgeModel
prefillKnowledgeModel = compileWith (germanyEvents ++ prefillEvents)

lockedValuePath :: String
lockedValuePath = fst rQ1

editableOptionsPath :: String
editableOptionsPath = fst rQ2

lockedFollowUpPath :: String
lockedFollowUpPath = fst unused_rQ2_aYes_fuQ1_aYes_fuq2

lockedListPath :: String
lockedListPath = fst rQ4

lockedListItemPath :: String
lockedListItemPath = fst rQ4_it1_q6

lockedItemValuePath :: String
lockedItemValuePath = fst rQ4_it1_q5_it1_question7

-- --------------------------------
-- HELPERS
-- --------------------------------
compileWith :: [KnowledgeModelEvent] -> KnowledgeModel
compileWith = either (error . show) id . compile Nothing

withPrefills :: [(U.UUID, Maybe QuestionPrefill)] -> KnowledgeModel -> KnowledgeModel
withPrefills prefills km = km {entities = km.entities {questions = foldr withPrefill km.entities.questions prefills}}
  where
    withPrefill (questionUuid, prefill) = M.adjust (`setPrefill` prefill) questionUuid
