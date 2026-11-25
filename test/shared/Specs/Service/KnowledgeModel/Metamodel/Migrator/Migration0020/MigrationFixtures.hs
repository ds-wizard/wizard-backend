module Specs.Service.KnowledgeModel.Metamodel.Migrator.Migration0020.MigrationFixtures where

import Data.Aeson.QQ

addQuestionEventIn =
  [aesonQQ|
    {
      "uuid": "23408471-d30b-4d12-965a-982169c86952",
      "parentUuid": "ce31a219-852b-49fd-a052-44a2ab803844",
      "entityUuid": "49817a48-f7a4-4a19-af35-d724c11029b8",
      "content": {
        "eventType": "AddQuestionEvent",
        "questionType": "ValueQuestion",
        "title": "Given name",
        "text": null,
        "requiredPhaseUuid": null,
        "annotations": [],
        "tagUuids": [],
        "valueType": "StringQuestionValueType",
        "validations": []
      },
      "createdAt": "2026-11-25T10:05:44.836Z"
    }
  |]

addQuestionEventOut =
  [aesonQQ|
    {
      "uuid": "23408471-d30b-4d12-965a-982169c86952",
      "parentUuid": "ce31a219-852b-49fd-a052-44a2ab803844",
      "entityUuid": "49817a48-f7a4-4a19-af35-d724c11029b8",
      "content": {
        "eventType": "AddQuestionEvent",
        "questionType": "ValueQuestion",
        "title": "Given name",
        "text": null,
        "requiredPhaseUuid": null,
        "annotations": [],
        "tagUuids": [],
        "prefill": null,
        "valueType": "StringQuestionValueType",
        "validations": []
      },
      "createdAt": "2026-11-25T10:05:44.836Z"
    }
  |]

editQuestionEventIn =
  [aesonQQ|
    {
      "uuid": "6f1e9a52-7b3c-4d1e-8a2f-3c4b5d6e7f80",
      "parentUuid": "ce31a219-852b-49fd-a052-44a2ab803844",
      "entityUuid": "49817a48-f7a4-4a19-af35-d724c11029b8",
      "content": {
        "eventType": "EditQuestionEvent",
        "questionType": "IntegrationQuestion",
        "title": { "changed": true, "value": "Person" },
        "text": { "changed": false },
        "requiredPhaseUuid": { "changed": false },
        "annotations": { "changed": false },
        "tagUuids": { "changed": false },
        "expertUuids": { "changed": false },
        "referenceUuids": { "changed": false },
        "integrationUuid": { "changed": false },
        "variables": { "changed": false }
      },
      "createdAt": "2026-11-25T10:05:47.861Z"
    }
  |]

editQuestionEventOut =
  [aesonQQ|
    {
      "uuid": "6f1e9a52-7b3c-4d1e-8a2f-3c4b5d6e7f80",
      "parentUuid": "ce31a219-852b-49fd-a052-44a2ab803844",
      "entityUuid": "49817a48-f7a4-4a19-af35-d724c11029b8",
      "content": {
        "eventType": "EditQuestionEvent",
        "questionType": "IntegrationQuestion",
        "title": { "changed": true, "value": "Person" },
        "text": { "changed": false },
        "requiredPhaseUuid": { "changed": false },
        "annotations": { "changed": false },
        "tagUuids": { "changed": false },
        "expertUuids": { "changed": false },
        "referenceUuids": { "changed": false },
        "prefill": { "changed": false },
        "integrationUuid": { "changed": false },
        "variables": { "changed": false }
      },
      "createdAt": "2026-11-25T10:05:47.861Z"
    }
  |]

addChapterEvent =
  [aesonQQ|
    {
      "uuid": "0b8f2c1d-4e5a-4b6c-9d7e-8f9a0b1c2d3e",
      "parentUuid": "ce31a219-852b-49fd-a052-44a2ab803844",
      "entityUuid": "7d6c5b4a-3e2f-4a1b-8c9d-0e1f2a3b4c5d",
      "content": {
        "eventType": "AddChapterEvent",
        "title": "Contributors",
        "text": null,
        "annotations": []
      },
      "createdAt": "2026-11-25T10:05:40.000Z"
    }
  |]
