module Shared.Localization.Messages.Settings.Public where

import Shared.Model.Localization.LocaleRecord

_ERROR_SERVICE_SETTINGS__ORGANIZATION_ONLY = LocaleRecord "error.service.settings.organization_only" "These settings exist only on the organization level, query parameter 'w' is not accepted" []

_ERROR_SERVICE_SETTINGS__OVERRIDE_NOT_ALLOWED = LocaleRecord "error.service.settings.override_not_allowed" "The organization does not allow workspaces to override these settings" []

_ERROR_SERVICE_SETTINGS__ROLE_NOT_IN_WORKSPACE = LocaleRecord "error.service.settings.role_not_in_workspace" "The default role must be a role of the workspace" []

_ERROR_SERVICE_SETTINGS__SUBMISSION_DEFINITION_ID_INVALID definitionId = LocaleRecord "error.service.settings.submission_definition_id_invalid" "The id '%s' of a submission definition must not be empty or contain '#'" [definitionId]

_ERROR_SERVICE_SETTINGS__SUBMISSION_DEFINITION_ID_DUPLICATE definitionId = LocaleRecord "error.service.settings.submission_definition_id_duplicate" "The id '%s' is used by more than one submission definition" [definitionId]

_ERROR_SERVICE_SETTINGS__MASKED_SECRET_TARGET_CHANGED definitionId = LocaleRecord "error.service.settings.masked_secret_target_changed" "The token URL, the authorization URL or the client of the submission definition '%s' changed, so the stored client secret cannot be kept: enter the client secret again" [definitionId]

_ERROR_SERVICE_SETTINGS__MASKED_SECRET_NOT_STORED definitionId = LocaleRecord "error.service.settings.masked_secret_not_stored" "The submission definition '%s' has no stored client secret: enter the client secret" [definitionId]
