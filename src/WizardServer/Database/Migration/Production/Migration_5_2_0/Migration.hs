module WizardServer.Database.Migration.Production.Migration_5_2_0.Migration (
  definition,
) where

import Control.Monad.Logger
import Data.Pool (Pool)
import Database.PostgreSQL.Migration.Entity
import Database.PostgreSQL.Simple

import WizardServer.Database.Migration.Production.Migration_5_0_0.Migration (runSql)

definition = (meta, migrate)

meta = MigrationMeta {mmNumber = 5002000, mmName = "Project event provenance, project invitations", mmDescription = "Add provenance to the project events, add the project email invitations"}

migrate :: Pool Connection -> LoggingT IO (Maybe Error)
migrate dbPool = do
  runSql dbPool "ALTER TABLE project_event ADD COLUMN IF NOT EXISTS provenance jsonb;"
  addSettingsProjectsInvitations dbPool
  createProjectInvitationTable dbPool
  createProjectInvitationSendTable dbPool
  return Nothing

addSettingsProjectsInvitations :: Pool Connection -> LoggingT IO ()
addSettingsProjectsInvitations dbPool =
  runSql
    dbPool
    "ALTER TABLE settings_projects \
    \    ADD COLUMN IF NOT EXISTS sharing_invitations_enabled boolean NOT NULL DEFAULT false, \
    \    ADD COLUMN IF NOT EXISTS sharing_invitation_expiration integer NOT NULL DEFAULT 14;"

createProjectInvitationTable :: Pool Connection -> LoggingT IO ()
createProjectInvitationTable dbPool =
  runSql
    dbPool
    "CREATE TABLE IF NOT EXISTS project_invitation ( \
    \    uuid uuid NOT NULL, \
    \    project_uuid uuid NOT NULL, \
    \    email varchar NOT NULL, \
    \    perms text[] NOT NULL, \
    \    hash varchar NOT NULL, \
    \    invited_by uuid, \
    \    expires_at timestamptz NOT NULL, \
    \    created_at timestamptz NOT NULL, \
    \    updated_at timestamptz NOT NULL, \
    \    tenant_uuid uuid NOT NULL, \
    \    CONSTRAINT project_invitation_pk PRIMARY KEY (uuid), \
    \    CONSTRAINT project_invitation_hash_key UNIQUE (hash), \
    \    CONSTRAINT project_invitation_project_uuid_email_key UNIQUE (project_uuid, email), \
    \    CONSTRAINT project_invitation_project_uuid_fk FOREIGN KEY (project_uuid) REFERENCES project (uuid) ON DELETE CASCADE, \
    \    CONSTRAINT project_invitation_invited_by_fk FOREIGN KEY (invited_by) REFERENCES user_entity (uuid) ON DELETE SET NULL, \
    \    CONSTRAINT project_invitation_tenant_uuid_fk FOREIGN KEY (tenant_uuid) REFERENCES tenant (uuid) ON DELETE CASCADE \
    \); \
    \CREATE INDEX IF NOT EXISTS project_invitation_email_index ON project_invitation (tenant_uuid, email);"

createProjectInvitationSendTable :: Pool Connection -> LoggingT IO ()
createProjectInvitationSendTable dbPool =
  runSql
    dbPool
    "CREATE TABLE IF NOT EXISTS project_invitation_send ( \
    \    user_uuid uuid NOT NULL, \
    \    created_at timestamptz NOT NULL, \
    \    tenant_uuid uuid NOT NULL, \
    \    CONSTRAINT project_invitation_send_user_uuid_fk FOREIGN KEY (user_uuid) REFERENCES user_entity (uuid) ON DELETE CASCADE, \
    \    CONSTRAINT project_invitation_send_tenant_uuid_fk FOREIGN KEY (tenant_uuid) REFERENCES tenant (uuid) ON DELETE CASCADE \
    \); \
    \CREATE INDEX IF NOT EXISTS project_invitation_send_user_index ON project_invitation_send (user_uuid, created_at);"
