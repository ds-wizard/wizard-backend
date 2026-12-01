module Shared.Service.Settings.SettingsSubmissionUtil where

import Control.Monad (forM_)
import Control.Monad.Except (MonadError, throwError)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)

import Shared.Localization.Messages.Settings.Public
import Shared.Model.Error.Error
import Shared.Model.Settings.Settings
import Shared.Util.Secret (maskedSecret, unmaskSecret)

definitionRequest :: SettingsSubmissionDefinition -> Maybe SettingsSubmissionServiceRequest
definitionRequest definition =
  case definition.target of
    HttpSubmissionTarget {request = request} -> Just request
    ZenodoSubmissionTarget {} -> Nothing

definitionProps :: SettingsSubmissionDefinition -> [String]
definitionProps definition =
  case definition.target of
    HttpSubmissionTarget {props = props} -> props
    ZenodoSubmissionTarget {} -> []

definitionOAuth :: SettingsSubmissionDefinition -> Maybe SettingsSubmissionOAuth
definitionOAuth definition =
  case definition.target of
    HttpSubmissionTarget {oauth = oauth} -> oauth
    ZenodoSubmissionTarget {} -> Nothing

mapDefinitionOAuth :: (SettingsSubmissionOAuth -> SettingsSubmissionOAuth) -> SettingsSubmissionDefinition -> SettingsSubmissionDefinition
mapDefinitionOAuth f definition =
  case definition.target of
    target@HttpSubmissionTarget {oauth = Just oauth} -> definition {target = target {oauth = Just (f oauth)}}
    _ -> definition

mapDefinitionRequest :: (SettingsSubmissionServiceRequest -> SettingsSubmissionServiceRequest) -> SettingsSubmissionDefinition -> SettingsSubmissionDefinition
mapDefinitionRequest f definition =
  case definition.target of
    target@HttpSubmissionTarget {request = request} -> definition {target = target {request = f request}}
    ZenodoSubmissionTarget {} -> definition

withDefinitionHeaders :: M.Map String String -> SettingsSubmissionDefinition -> SettingsSubmissionDefinition
withDefinitionHeaders headers = mapDefinitionRequest (\request -> request {headers = headers})

findDefinition :: String -> SettingsSubmission -> Maybe SettingsSubmissionDefinition
findDefinition definitionId settings = L.find ((== definitionId) . (.sId)) settings.definitions

isExportOf :: String -> String -> String -> SettingsSubmissionExport -> Bool
isExportOf templateId templateVersion formatName export = export.id == templateId && export.version == templateVersion && export.formatName == formatName

-- The OAuth client secret of a definition with ******** replaced by the stored one (of the definition with the same id);
-- refused when the token URL, the authorization URL or the client changes, so that a stored secret is never sent to
-- another server, and when there is no stored secret to keep
unmaskDefinitionOAuthSecret :: Maybe SettingsSubmission -> SettingsSubmissionDefinition -> Either AppError SettingsSubmissionDefinition
unmaskDefinitionOAuthSecret mStored definition =
  case definitionOAuth definition of
    Just oauth | oauth.clientSecret == maskedSecret ->
      case mStored >>= findDefinition definition.sId >>= definitionOAuth of
        Just stored
          | stored.tokenUrl /= oauth.tokenUrl || stored.authorizeUrl /= oauth.authorizeUrl || stored.clientId /= oauth.clientId ->
              Left . UserError $ _ERROR_SERVICE_SETTINGS__MASKED_SECRET_TARGET_CHANGED definition.sId
          | not (null stored.clientSecret) ->
              Right $ mapDefinitionOAuth (\o -> o {clientSecret = unmaskSecret stored.clientSecret o.clientSecret}) definition
        _ -> Left . UserError $ _ERROR_SERVICE_SETTINGS__MASKED_SECRET_NOT_STORED definition.sId
    _ -> Right definition

-- The ids of the definitions identify them (user properties, OAuth connections "submission:<id>#<hash>", submissions):
-- they must be unique and must not be empty or contain the separator '#'
validateSubmissionDefinitions :: MonadError AppError m => SettingsSubmission -> m ()
validateSubmissionDefinitions settings = do
  let ids = fmap (.sId) settings.definitions
  forM_ (L.find (\definitionId -> null definitionId || '#' `elem` definitionId) ids) $
    throwError . UserError . _ERROR_SERVICE_SETTINGS__SUBMISSION_DEFINITION_ID_INVALID
  forM_ (listToMaybe [definitionId | (definitionId : _ : _) <- L.group (L.sort ids)]) $
    throwError . UserError . _ERROR_SERVICE_SETTINGS__SUBMISSION_DEFINITION_ID_DUPLICATE
