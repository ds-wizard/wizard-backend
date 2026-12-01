module Shared.Service.Settings.SettingsSubmissionUtil where

import qualified Data.List as L
import qualified Data.Map.Strict as M

import Shared.Model.Error.Error
import Shared.Model.Settings.Settings
import Shared.Util.Secret (unmaskFor)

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

-- The OAuth client secret of a definition with ******** replaced by the stored one; refused when the token URL, the
-- authorization URL or the client changes, so that a stored secret is never sent to another server
unmaskDefinitionOAuthSecret :: Maybe SettingsSubmission -> SettingsSubmissionDefinition -> Either AppError SettingsSubmissionDefinition
unmaskDefinitionOAuthSecret mStored definition =
  case definitionOAuth definition of
    Nothing -> Right definition
    Just oauth ->
      let mStoredOAuth = mStored >>= findDefinition definition.sId >>= definitionOAuth
          storedSecret = maybe "" (.clientSecret) mStoredOAuth
          targetChanged = maybe False (\stored -> stored.tokenUrl /= oauth.tokenUrl || stored.authorizeUrl /= oauth.authorizeUrl || stored.clientId /= oauth.clientId) mStoredOAuth
          label = "token URL, authorization URL or client of the submission definition " ++ definition.sId
       in (\secret -> mapDefinitionOAuth (\o -> o {clientSecret = secret}) definition) <$> unmaskFor targetChanged label storedSecret oauth.clientSecret
