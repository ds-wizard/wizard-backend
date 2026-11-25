module Specs.Service.KnowledgeModel.Metamodel.Migrator.Migration0020.MigrationSpec (
  spec,
) where

import Test.Hspec
import Test.Hspec.Expectations.Json

import Specs.Service.KnowledgeModel.Metamodel.Migrator.Migration0020.MigrationFixtures as Fixtures
import Specs.Service.KnowledgeModel.Metamodel.Migrator.TestFixtures as Fixtures

import Shared.Service.KnowledgeModel.Metamodel.Migrator.EventMigrator as EventMigrator

runMigration20 input =
  case EventMigrator.migrate Fixtures.defaultContext 20 21 input of
    (Left msg) -> error msg
    (Right [res]) -> res
    _ -> error "Invalid result"

spec :: Spec
spec = do
  it "migrates AddQuestionEvent" $
    runMigration20 Fixtures.addQuestionEventIn `shouldBeJson` Fixtures.addQuestionEventOut
  it "migrates EditQuestionEvent" $
    runMigration20 Fixtures.editQuestionEventIn `shouldBeJson` Fixtures.editQuestionEventOut
  it "migrates AddChapterEvent (unchanged)" $
    runMigration20 Fixtures.addChapterEvent `shouldBeJson` Fixtures.addChapterEvent
