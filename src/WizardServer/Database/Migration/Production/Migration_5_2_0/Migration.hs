module WizardServer.Database.Migration.Production.Migration_5_2_0.Migration (
  definition,
) where

import Control.Monad.Logger
import Data.Pool (Pool)
import Database.PostgreSQL.Migration.Entity
import Database.PostgreSQL.Simple

import WizardServer.Database.Migration.Production.Migration_5_0_0.Migration (runSql)

definition = (meta, migrate)

meta = MigrationMeta {mmNumber = 5002000, mmName = "Project event provenance", mmDescription = "Add provenance to the project events"}

migrate :: Pool Connection -> LoggingT IO (Maybe Error)
migrate dbPool = do
  runSql dbPool "ALTER TABLE project_event ADD COLUMN IF NOT EXISTS provenance jsonb;"
  return Nothing
