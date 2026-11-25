module Specs.Service.Project.Prefill.PrefillRendererSpec where

import Data.Aeson
import Data.Either (isLeft)
import qualified Data.UUID as U
import Test.Hspec hiding (shouldBe)
import Test.Hspec.Expectations.Pretty

import Shared.Database.Migration.Development.KnowledgeModel.Data.AnswersAndFollowUpQuestions
import Shared.Database.Migration.Development.KnowledgeModel.Data.Chapters
import Shared.Database.Migration.Development.KnowledgeModel.Data.Event.KnowledgeModelPrefillEvents
import Shared.Database.Migration.Development.KnowledgeModel.Data.Questions
import Shared.Database.Migration.Development.Project.Data.ProjectReplies
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.Project.Prefill.PrefillTarget
import Shared.Model.Project.ProjectReply
import Shared.Model.Project.ProjectUtil
import Shared.Service.Project.Prefill.PrefillRenderer
import Shared.Service.Project.Prefill.PrefillScope
import Shared.Util.JSON (eitherDecodeFromString)

import Specs.Service.Project.Prefill.Common

prefillRendererSpec =
  describe "PrefillRenderer" $ do
    describe "renderPrefillTemplates" $ do
      it "renders without HTML escaping" $ do
        -- WHEN:
        results <- renderPrefillTemplates ["{{ item.name }}"] person
        -- THEN:
        results `shouldBe` [Right "Tom & Jerry's <Lab>"]
      it "keeps the output of tojson valid JSON" $ do
        -- WHEN:
        results <- renderPrefillTemplates ["{{ item.tags | tojson }}"] person
        -- THEN:
        fmap (>>= eitherDecodeFromString) results `shouldBe` [Right ["<a href=\"x\">" :: String]]
      it "fails only the broken template" $ do
        -- WHEN:
        results <- renderPrefillTemplates ["{{ item.name }", "{{ item.name }}"] person
        -- THEN:
        fmap isLeft results `shouldBe` [True, False]
    describe "padRenderResults" $ do
      it "gives a failure of the whole call to every template" $
        padRenderResults 3 [Left "Failed to render Jinja template"] `shouldBe` replicate 3 (Left "Failed to render Jinja template")
      it "keeps the results of the templates" $
        padRenderResults 2 [Left "unexpected '}'", Right "Jane Doe"] `shouldBe` [Left "unexpected '}'", Right "Jane Doe"]
    describe "renderPrefillTargets" $ do
      it "renders every new item from its element" $ do
        -- WHEN:
        targets <- renderPrefillTargets listKnowledgeModel 1000 people listTargets
        -- THEN:
        fmap toShape targets
          `shouldBe` [ Shape
                         (PrefillItems [firstPerson, secondPerson])
                         False
                         [ [answered q4_it1_q6_answerYes, Shape (PrefillItems [alice]) False [[Shape (PrefillValue (StringReply "Alice") []) False []]]]
                         , [answered q4_it1_q6_answerNo, Shape PrefillEmpty False []]
                         ]
                     ]
        fmap (fmap (.path) . (.targets)) (concatMap (.items) targets) `shouldBe` fmap itemTargetPaths (concatMap (.items) targets)
      it "stops at the limit of new items, nested ones included" $ do
        -- WHEN:
        targets <- renderPrefillTargets listKnowledgeModel 2 people listTargets
        -- THEN:
        fmap toShape targets
          `shouldBe` [ Shape
                         (PrefillItems [firstPerson, secondPerson])
                         True
                         [[answered q4_it1_q6_answerYes, Shape (PrefillItems [alice]) False [[Shape (PrefillValue (StringReply "Alice") []) False []]]]]
                     ]

data Shape = Shape PrefillOutcome Bool [[Shape]]
  deriving (Show, Eq)

toShape :: PrefillTarget -> Shape
toShape target = Shape target.outcome target.itemsDropped (fmap (fmap toShape . (.targets)) target.items)

answered :: Answer -> Shape
answered answer = Shape (PrefillValue (AnswerReply answer.uuid) []) False []

itemTargetPaths :: PrefillItem -> [String]
itemTargetPaths item = [createReplyKey [chapter2.uuid, question4.uuid, item.uuid, questionUuid] | questionUuid <- [q4_it1_question6.uuid, q4_it1_question5.uuid]]

listKnowledgeModel :: KnowledgeModel
listKnowledgeModel =
  withPrefills
    [ (question4.uuid, prefillFrom listSourceQuestionUuid "{{ item.people | tojson }}")
    , (q4_it1_question5.uuid, prefillFrom question4.uuid "{{ item.children | tojson }}")
    , (q4_it1_question6.uuid, prefillFrom question4.uuid "{{ item.answer }}")
    , (q4_it1_q5_it2_question8.uuid, prefillFrom q4_it1_question5.uuid "{{ item.name }}")
    ]
    prefillKnowledgeModel

listTargets :: [(String, Question)]
listTargets = findPrefillTargets listKnowledgeModel listSourceQuestionPath listSourceQuestionUuid

prefillFrom :: U.UUID -> String -> Maybe QuestionPrefill
prefillFrom sourceUuid template = Just (QuestionPrefill {sourceQuestionUuid = sourceUuid, template = template, integrationOnly = False})

person :: Value
person = object ["name" .= ("Tom & Jerry's <Lab>" :: String), "tags" .= ["<a href=\"x\">" :: String]]

people :: Value
people = object ["people" .= [firstPerson, secondPerson]]

firstPerson :: Value
firstPerson = object ["answer" .= q4_it1_q6_answerYes.uuid, "children" .= [alice]]

secondPerson :: Value
secondPerson = object ["answer" .= q4_it1_q6_answerNo.uuid, "children" .= ([] :: [Value])]

alice :: Value
alice = object ["name" .= ("Alice" :: String)]
