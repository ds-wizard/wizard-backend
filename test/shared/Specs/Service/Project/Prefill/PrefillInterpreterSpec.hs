module Specs.Service.Project.Prefill.PrefillInterpreterSpec where

import Data.Aeson
import qualified Data.UUID as U
import Test.Hspec hiding (shouldBe)
import Test.Hspec.Expectations.Pretty

import Shared.Database.Migration.Development.KnowledgeModel.Data.AnswersAndFollowUpQuestions
import Shared.Database.Migration.Development.KnowledgeModel.Data.Choices
import Shared.Database.Migration.Development.KnowledgeModel.Data.Questions
import Shared.Localization.Messages.WizardPublic
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.Project.Prefill.PrefillTarget
import Shared.Model.Project.ProjectReply
import Shared.Service.Project.Prefill.PrefillInterpreter

import Specs.Service.Project.Prefill.Common

prefillInterpreterSpec =
  describe "PrefillInterpreter" $ do
    describe "any target" $ do
      createTest "an empty output is no value" question1' "  \n " PrefillEmpty
      createTest "an empty array is no value for a value question" question1' " [] " PrefillEmpty
      createTest "an empty array is no value for an options question" question2' "[ ]" PrefillEmpty
      createTest "an empty array is no value for an integration question" question9' "[]" PrefillEmpty
      it "a failed template is a failure" $
        interpretPrefill prefillKnowledgeModel question1' (Left "unexpected '}'")
          `shouldBe` PrefillFailure [_WARNING_PREFILL__TEMPLATE_FAILED "unexpected '}'"]
      createTest "an Item select target is a failure" question13' "anything" (PrefillFailure [])
    describe "value question" $ do
      createTest "a trimmed string" question1' "  0000-0002-1825-0097 \n" (PrefillValue (StringReply "0000-0002-1825-0097") [])
      createTest
        "a value failing a validation of the question"
        question1'
        "Jane Doe"
        (PrefillFailure [_ERROR_VALIDATION__PROJECT_EVENT_VALUE_VALIDATION (show OrcidQuestionValidation)])
      createTest
        "a value of another value type"
        (ValueQuestion' numberQuestion)
        "twelve"
        (PrefillFailure [_ERROR_VALIDATION__PROJECT_EVENT_VALUE_TYPE (show NumberQuestionValueType)])
    describe "options question" $ do
      createTest "an answer UUID" question2' (U.toString q2_answerNo.uuid) (PrefillValue (AnswerReply q2_answerNo.uuid) [])
      createTest "an unknown answer" question2' "PI" (PrefillFailure [_WARNING_PREFILL__UNKNOWN_ANSWER "PI" question2.title])
    describe "multi-choice question" $ do
      createTest
        "an array of choice UUIDs"
        question11'
        (choices [q11_choice1.uuid, q11_choice2.uuid])
        (PrefillValue (MultiChoiceReply [q11_choice1.uuid, q11_choice2.uuid]) [])
      createTest
        "the valid choices and a warning per unknown one"
        question11'
        ("[\"PI\", \"" ++ U.toString q11_choice1.uuid ++ "\", \"Researcher\"]")
        (PrefillValue (MultiChoiceReply [q11_choice1.uuid]) [unknownChoice "PI", unknownChoice "Researcher"])
      createTest "no valid choice" question11' "[\"PI\"]" (PrefillFailure [unknownChoice "PI"])
      createTest "an empty array is no value" question11' "[]" PrefillEmpty
      createTest "invalid JSON" question11' "PI" (PrefillFailure [_WARNING_PREFILL__INVALID_JSON "PI"])
      createTest "another JSON shape" question11' "{\"a\": 1}" (PrefillFailure [_WARNING_PREFILL__UNEXPECTED_JSON "an array of choice UUIDs" "{\"a\": 1}"])
    describe "integration question" $ do
      createTest
        "an object with value and raw"
        question9'
        "{\"value\": \"Jane Doe\", \"raw\": {\"id\": 1}}"
        (PrefillValue (IntegrationReply (IntegrationType "Jane Doe" (object ["id" .= (1 :: Int)]))) [])
      createTest "a plain text when the integration allows a custom reply" question9' "Jane Doe" (PrefillValue (IntegrationReply (PlainType "Jane Doe")) [])
      createTest
        "a plain text for a plugin integration"
        question10'
        "Jane Doe"
        (PrefillFailure [_WARNING_PREFILL__CUSTOM_REPLY_DISABLED "Jane Doe" question10.title])
      createTest
        "an object without raw"
        question9'
        "{\"value\": \"Jane Doe\"}"
        (PrefillFailure [_WARNING_PREFILL__UNEXPECTED_JSON "an object with value and raw" "{\"value\": \"Jane Doe\"}"])
    describe "list question" $ do
      createTest
        "one item per element of an array"
        question4'
        "[{\"name\": \"Alice\"}, {\"name\": \"Bob\"}]"
        (PrefillItems [object ["name" .= ("Alice" :: String)], object ["name" .= ("Bob" :: String)]])
      createTest "an empty array is no value" question4' "[]" PrefillEmpty
      createTest "another JSON shape" question4' "{\"a\": 1}" (PrefillFailure [_WARNING_PREFILL__UNEXPECTED_JSON "an array" "{\"a\": 1}"])
      createTest "invalid JSON" question4' "Alice" (PrefillFailure [_WARNING_PREFILL__INVALID_JSON "Alice"])

createTest :: String -> Question -> String -> PrefillOutcome -> SpecWith ()
createTest title question output expOutcome =
  it title $
    -- WHEN:
    do
      let outcome = interpretPrefill prefillKnowledgeModel question (Right output)
      -- THEN:
      outcome `shouldBe` expOutcome

numberQuestion :: ValueQuestion
numberQuestion = question1 {valueType = NumberQuestionValueType, validations = []}

choices :: [U.UUID] -> String
choices uuids = show (fmap U.toString uuids)

unknownChoice choice = _WARNING_PREFILL__UNKNOWN_CHOICE choice question11.title
