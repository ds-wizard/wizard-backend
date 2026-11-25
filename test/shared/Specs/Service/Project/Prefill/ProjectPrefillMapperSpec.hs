module Specs.Service.Project.Prefill.ProjectPrefillMapperSpec where

import Data.Aeson
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Maybe (fromJust)
import qualified Data.UUID as U
import Test.Hspec hiding (shouldBe)
import Test.Hspec.Expectations.Pretty

import Shared.Api.Resource.Project.Prefill.ProjectPrefillDTO
import Shared.Constant.Project
import Shared.Database.Migration.Development.KnowledgeModel.Data.AnswersAndFollowUpQuestions
import Shared.Database.Migration.Development.KnowledgeModel.Data.Chapters
import Shared.Database.Migration.Development.KnowledgeModel.Data.Choices
import Shared.Database.Migration.Development.KnowledgeModel.Data.Event.KnowledgeModelPrefillEvents
import Shared.Database.Migration.Development.KnowledgeModel.Data.Questions
import Shared.Database.Migration.Development.KnowledgeModel.Data.Tags
import Shared.Database.Migration.Development.Project.Data.ProjectReplies
import Shared.Localization.Messages.WizardPublic
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.KnowledgeModel.KnowledgeModelLenses
import Shared.Model.Localization.LocaleRecord
import Shared.Model.Project.Prefill.PrefillTarget
import Shared.Model.Project.ProjectReply
import Shared.Model.Project.ProjectUtil
import Shared.Service.KnowledgeModel.KnowledgeModelFilter
import Shared.Service.Project.Prefill.ProjectPrefillMapper
import Shared.Util.Date
import Shared.Util.Uuid

import Specs.Service.Project.Prefill.Common

projectPrefillMapperSpec =
  describe "ProjectPrefillMapper" $ do
    describe "editable target" $ do
      createTest
        "fills an empty target"
        (M.delete editableOptionsPath fReplies)
        [target editableOptionsPath (PrefillValue answerNo [])]
        [change editableOptionsPath FillPrefillChangeKind Nothing (Just answerNo) Nothing []]
      createTest
        "overwrites a manual answer"
        fReplies
        [target editableOptionsPath (PrefillValue answerNo [])]
        [change editableOptionsPath OverwritePrefillChangeKind (Just answerYes) (Just answerNo) Nothing []]
      createTest
        "fills a target prefilled from the same source again"
        (withReply editableOptionsPath answerYes (Just chapterSourceProvenance) fReplies)
        [target editableOptionsPath (PrefillValue answerNo [])]
        [change editableOptionsPath FillPrefillChangeKind (Just answerYes) (Just answerNo) Nothing []]
      createTest
        "overwrites a target prefilled from another source"
        (withReply editableOptionsPath answerYes (Just listSourceProvenance) fReplies)
        [target editableOptionsPath (PrefillValue answerNo [])]
        [change editableOptionsPath OverwritePrefillChangeKind (Just answerYes) (Just answerNo) Nothing []]
      createTest
        "fills an empty multi-choice reply and keeps the warnings of a partial value"
        (withReply multiChoicePath (MultiChoiceReply []) Nothing fReplies)
        [target multiChoicePath (PrefillValue (MultiChoiceReply [q11_choice1.uuid]) [unknownChoice])]
        [change multiChoicePath FillPrefillChangeKind (Just (MultiChoiceReply [])) (Just (MultiChoiceReply [q11_choice1.uuid])) Nothing [unknownChoice]]
      createTest "skips an empty output" fReplies [target editableOptionsPath PrefillEmpty] []
      createTest
        "warns on a failure and keeps the answer"
        fReplies
        [target editableOptionsPath (PrefillFailure [unknownAnswer])]
        [change editableOptionsPath WarningPrefillChangeKind (Just answerYes) Nothing Nothing [unknownAnswer]]
    describe "locked target" $ do
      createTest
        "sets the value"
        fReplies
        [target lockedValuePath (PrefillValue orcid [])]
        [change lockedValuePath LockedPrefillChangeKind (Just (snd rQ1).value) (Just orcid) Nothing []]
      createTest
        "clears the reply on an empty output"
        fReplies
        [target lockedValuePath PrefillEmpty]
        [change lockedValuePath LockedPrefillChangeKind (Just (snd rQ1).value) Nothing Nothing []]
      createTest
        "clears the reply on a failure and keeps the warning"
        fReplies
        [target lockedValuePath (PrefillFailure [unknownAnswer])]
        [change lockedValuePath LockedPrefillChangeKind (Just (snd rQ1).value) Nothing Nothing [unknownAnswer]]
      createTest "skips an empty output without a reply" (M.delete lockedValuePath fReplies) [target lockedValuePath PrefillEmpty] []
      createTest
        "warns on a failure without a reply"
        (M.delete lockedValuePath fReplies)
        [target lockedValuePath (PrefillFailure [unknownAnswer])]
        [change lockedValuePath WarningPrefillChangeKind Nothing Nothing Nothing [unknownAnswer]]
      createTest
        "prefills a follow-up of an unselected answer"
        fReplies
        [target lockedFollowUpPath (PrefillValue (AnswerReply q2_aYes_fuq1_aYes_fuq2_answerYes.uuid) [])]
        [change lockedFollowUpPath LockedPrefillChangeKind Nothing (Just (AnswerReply q2_aYes_fuq1_aYes_fuq2_answerYes.uuid)) Nothing []]
    describe "editable list" $ do
      createListTest
        "adds every new item in its own group, nested lists included"
        fReplies
        [ editableList (PrefillItems [element, element]) [PrefillItem itemA [nestedList itemA, answeredItem itemA], PrefillItem itemB []]
        ]
        [ change lockedListPath AddItemPrefillChangeKind (Just currentItems) (Just (ItemListReply [itemA])) (Just itemA) []
        , change (itemPath itemA q4_it1_question5.uuid) AddItemPrefillChangeKind Nothing (Just (ItemListReply [itemC])) (Just itemA) []
        , change (itemPath itemA q4_it1_question6.uuid) LockedPrefillChangeKind Nothing (Just answerItemYes) (Just itemA) []
        , change lockedListPath AddItemPrefillChangeKind (Just currentItems) (Just (ItemListReply [itemB])) (Just itemB) []
        ]
      createListTest
        "warns about the dropped items"
        fReplies
        [(editableList (PrefillItems [element, element]) [PrefillItem itemA []]) {itemsDropped = True}]
        [ change lockedListPath WarningPrefillChangeKind (Just currentItems) Nothing Nothing [tooManyItems]
        , change lockedListPath AddItemPrefillChangeKind (Just currentItems) (Just (ItemListReply [itemA])) (Just itemA) []
        ]
    describe "locked list" $ do
      createListTest
        "replaces the items and clears the references to the removed ones"
        (withReply referencePath (ItemSelectReply rQ4_it1) Nothing fReplies)
        [lockedList (PrefillItems [element]) [PrefillItem itemA [answeredItem itemA]]]
        [ change lockedListPath LockedPrefillChangeKind (Just currentItems) (Just (ItemListReply [itemA])) Nothing []
        , change (itemPath itemA q4_it1_question6.uuid) LockedPrefillChangeKind Nothing (Just answerItemYes) (Just itemA) []
        , change referencePath ClearReferencePrefillChangeKind (Just (ItemSelectReply rQ4_it1)) Nothing Nothing [referenceCleared]
        ]
      createListTest
        "clears the items and the references to items of lists nested in them"
        (withReply referencePath (ItemSelectReply rQ4_it1_q5_it1) Nothing fReplies)
        [lockedList PrefillEmpty []]
        [ change lockedListPath LockedPrefillChangeKind (Just currentItems) (Just (ItemListReply [])) Nothing []
        , change referencePath ClearReferencePrefillChangeKind (Just (ItemSelectReply rQ4_it1_q5_it1)) Nothing Nothing [referenceCleared]
        ]
      createListTest
        "keeps the references inside the removed items and to other items"
        (withReply referenceInItemPath (ItemSelectReply rQ4_it1) Nothing (withReply referencePath (ItemSelectReply itemC) Nothing fReplies))
        [lockedList PrefillEmpty []]
        [change lockedListPath LockedPrefillChangeKind (Just currentItems) (Just (ItemListReply [])) Nothing []]
      createListTest
        "clears the items on a failure and keeps the warning"
        fReplies
        [lockedList (PrefillFailure [invalidJson]) []]
        [change lockedListPath LockedPrefillChangeKind (Just currentItems) (Just (ItemListReply [])) Nothing [invalidJson]]
      createListTest "skips an empty output without a reply" (M.delete lockedListPath fReplies) [lockedList PrefillEmpty []] []
      createListTest
        "keeps the items and the references when new items were dropped"
        (withReply referencePath (ItemSelectReply rQ4_it1) Nothing fReplies)
        [(lockedList (PrefillItems [element, element]) [PrefillItem itemA [answeredItem itemA]]) {itemsDropped = True}]
        [change lockedListPath WarningPrefillChangeKind (Just currentItems) Nothing Nothing [tooManyItems]]
      it "skips the references of questions the question tags filter out" $
        -- GIVEN:
        do
          let km = filterKnowledgeModel [tagDataScience.uuid] prefillKnowledgeModel
          let replies = withReply referencePath (ItemSelectReply rQ4_it1) Nothing fReplies
          -- WHEN:
          let dto = toProjectPrefillDTO km projectEventBatchLimit replies listSourceQuestionPath [lockedList PrefillEmpty []]
          -- THEN:
          dto.changes `shouldBe` [change lockedListPath LockedPrefillChangeKind (Just currentItems) (Just (ItemListReply [])) Nothing []]
    describe "freshness" $
      it "lists the source, the targets and the cleared references" $
        -- GIVEN:
        do
          let replies = withReply referencePath (ItemSelectReply rQ4_it1) Nothing fReplies
          let targets = [lockedList PrefillEmpty [], target (fst rQ3) PrefillEmpty]
          -- WHEN:
          let dto = toProjectPrefillDTO prefillKnowledgeModel projectEventBatchLimit replies listSourceQuestionPath targets
          -- THEN:
          dto.freshness
            `shouldBe` [ ProjectPrefillFreshnessDTO {path = listSourceQuestionPath, current = Nothing}
                       , ProjectPrefillFreshnessDTO {path = lockedListPath, current = Just currentItems}
                       , ProjectPrefillFreshnessDTO {path = fst rQ3, current = Just (snd rQ3).value}
                       , ProjectPrefillFreshnessDTO {path = referencePath, current = Just (ItemSelectReply rQ4_it1)}
                       ]

createTest :: String -> M.Map String Reply -> [PrefillTarget] -> [ProjectPrefillChangeDTO] -> SpecWith ()
createTest title replies targets expChanges =
  it title $
    -- WHEN:
    do
      let dto = toProjectPrefillDTO prefillKnowledgeModel projectEventBatchLimit replies chapterSourceQuestionPath targets
      -- THEN:
      dto.changes `shouldBe` expChanges

createListTest :: String -> M.Map String Reply -> [PrefillTarget] -> [ProjectPrefillChangeDTO] -> SpecWith ()
createListTest title replies targets expChanges =
  it title $
    -- WHEN:
    do
      let dto = toProjectPrefillDTO prefillKnowledgeModel projectEventBatchLimit replies listSourceQuestionPath targets
      -- THEN:
      dto.changes `shouldBe` expChanges

target :: String -> PrefillOutcome -> PrefillTarget
target path outcome = PrefillTarget {path = path, question = questionAt path, outcome = outcome, items = [], itemsDropped = False}

lockedList :: PrefillOutcome -> [PrefillItem] -> PrefillTarget
lockedList outcome items = (target lockedListPath outcome) {items = items}

editableList :: PrefillOutcome -> [PrefillItem] -> PrefillTarget
editableList outcome items = (lockedList outcome items) {question = setPrefill (questionAt lockedListPath) (Just (editablePrefillFrom listSourceQuestionUuid))}

nestedList :: U.UUID -> PrefillTarget
nestedList itemUuid = (target (itemPath itemUuid q4_it1_question5.uuid) (PrefillItems [element])) {items = [PrefillItem itemC []]}

answeredItem :: U.UUID -> PrefillTarget
answeredItem itemUuid = target (itemPath itemUuid q4_it1_question6.uuid) (PrefillValue answerItemYes [])

questionAt :: String -> Question
questionAt path = fromJust (readReplyKey path >>= fmap snd . L.unsnoc >>= (`M.lookup` getQuestionsM prefillKnowledgeModel))

change :: String -> ProjectPrefillChangeKind -> Maybe ReplyValue -> Maybe ReplyValue -> Maybe U.UUID -> [LocaleRecord] -> ProjectPrefillChangeDTO
change path kind current value group warnings =
  ProjectPrefillChangeDTO {path = path, kind = kind, current = current, value = value, group = group, warnings = warnings}

withReply :: String -> ReplyValue -> Maybe ProjectEventProvenance -> M.Map String Reply -> M.Map String Reply
withReply path value provenance = M.insert path (Reply {value = value, createdBy = Nothing, createdAt = dt' 2018 1 21, provenance = provenance})

itemPath :: U.UUID -> U.UUID -> String
itemPath itemUuid questionUuid = createReplyKey [chapter2.uuid, question4.uuid, itemUuid, questionUuid]

multiChoicePath :: String
multiChoicePath = createReplyKey [chapter3.uuid, question11.uuid]

referencePath :: String
referencePath = createReplyKey [chapter3.uuid, question13.uuid]

referenceInItemPath :: String
referenceInItemPath = createReplyKey [chapter2.uuid, question4.uuid, rQ4_it1, question13.uuid]

itemA :: U.UUID
itemA = u' "7c4f3b08-9e2d-4a6b-b137-5d8e9f1a3c01"

itemB :: U.UUID
itemB = u' "7c4f3b08-9e2d-4a6b-b137-5d8e9f1a3c02"

itemC :: U.UUID
itemC = u' "7c4f3b08-9e2d-4a6b-b137-5d8e9f1a3c03"

element :: Value
element = object ["name" .= ("Jane Doe" :: String)]

answerNo :: ReplyValue
answerNo = AnswerReply q2_answerNo.uuid

answerYes :: ReplyValue
answerYes = AnswerReply q2_answerYes.uuid

answerItemYes :: ReplyValue
answerItemYes = AnswerReply q4_it1_q6_answerYes.uuid

orcid :: ReplyValue
orcid = StringReply "0000-0002-1825-0097"

currentItems :: ReplyValue
currentItems = ItemListReply [rQ4_it1, rQ4_it2]

unknownAnswer :: LocaleRecord
unknownAnswer = _WARNING_PREFILL__UNKNOWN_ANSWER "PI" question2.title

unknownChoice :: LocaleRecord
unknownChoice = _WARNING_PREFILL__UNKNOWN_CHOICE "PI" question11.title

invalidJson :: LocaleRecord
invalidJson = _WARNING_PREFILL__INVALID_JSON "Jane Doe"

referenceCleared :: LocaleRecord
referenceCleared = _WARNING_PREFILL__REFERENCE_CLEARED question13.title

tooManyItems :: LocaleRecord
tooManyItems = _WARNING_PREFILL__TOO_MANY_ITEMS projectEventBatchLimit
