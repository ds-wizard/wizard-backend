module Shared.Model.Settings.Settings where

import qualified Data.Map.Strict as M
import qualified Data.UUID as U
import GHC.Generics

import Shared.Model.Config.SimpleFeature
import Shared.Model.Project.Project

data SettingsAuthentication = SettingsAuthentication
  { registrationEnabled :: Bool
  , nonAdminLoginEnabled :: Bool
  , sessionExpiration :: Integer
  , userEmailLinkExpiration :: Integer
  , twoFactorAuth :: SettingsAuthenticationTwoFactorAuth
  }
  deriving (Generic, Eq, Show)

data SettingsAuthenticationTwoFactorAuth = SettingsAuthenticationTwoFactorAuth
  { enabled :: Bool
  , codeLength :: Int
  , expiration :: Int
  }
  deriving (Generic, Eq, Show)

data SettingsUsers = SettingsUsers
  { affiliations :: [String]
  }
  deriving (Generic, Eq, Show)

data SettingsRoles = SettingsRoles
  { defaultRoleUuid :: U.UUID
  }
  deriving (Generic, Eq, Show)

data SettingsLoginScreen = SettingsLoginScreen
  { loginInfo :: Maybe String
  , loginInfoSidebar :: Maybe String
  , announcements :: [SettingsAnnouncement]
  }
  deriving (Generic, Eq, Show)

data SettingsAnnouncement = SettingsAnnouncement
  { content :: String
  , level :: SettingsAnnouncementLevelType
  }
  deriving (Generic, Eq, Show)

data SettingsAnnouncementLevelType
  = InfoAnnouncementLevelType
  | WarningAnnouncementLevelType
  | CriticalAnnouncementLevelType
  deriving (Generic, Eq, Show, Read)

data SettingsRegistry = SettingsRegistry
  { enabled :: Bool
  , apiKey :: String
  }
  deriving (Generic, Eq, Show)

data SettingsFeatures = SettingsFeatures
  { aiAssistantEnabled :: Bool
  , toursEnabled :: Bool
  }
  deriving (Generic, Eq, Show)

data SettingsLookAndFeel = SettingsLookAndFeel
  { appTitle :: Maybe String
  , logoUrl :: Maybe String
  , primaryColor :: Maybe String
  }
  deriving (Generic, Eq, Show)

data SettingsDashboardAndMenu = SettingsDashboardAndMenu
  { customMenuLinks :: [SettingsCustomMenuLink]
  , announcements :: [SettingsAnnouncement]
  }
  deriving (Generic, Eq, Show)

data SettingsCustomMenuLink = SettingsCustomMenuLink
  { icon :: String
  , title :: String
  , url :: String
  , newWindow :: Bool
  }
  deriving (Generic, Eq, Show)

data SettingsProjects = SettingsProjects
  { projectVisibility :: SettingsProjectsVisibility
  , projectSharing :: SettingsProjectsSharing
  , projectCreation :: ProjectCreation
  , projectTagging :: SettingsProjectsTagging
  , summaryReport :: SimpleFeature
  }
  deriving (Generic, Eq, Show)

data SettingsProjectsVisibility = SettingsProjectsVisibility
  { enabled :: Bool
  , defaultValue :: ProjectVisibility
  }
  deriving (Generic, Eq, Show)

data SettingsProjectsSharing = SettingsProjectsSharing
  { enabled :: Bool
  , defaultValue :: ProjectSharing
  , anonymousEnabled :: Bool
  }
  deriving (Generic, Eq, Show)

data ProjectCreation
  = CustomProjectCreation
  | TemplateProjectCreation
  | TemplateAndCustomProjectCreation
  deriving (Generic, Eq, Show, Read)

data SettingsProjectsTagging = SettingsProjectsTagging
  { enabled :: Bool
  , tags :: [String]
  }
  deriving (Generic, Eq, Show)

data SettingsSupport = SettingsSupport
  { supportEmail :: Maybe String
  , supportSiteName :: Maybe String
  , supportSiteUrl :: Maybe String
  , supportSiteIcon :: Maybe String
  }
  deriving (Generic, Eq, Show)

data SettingsSubmission = SettingsSubmission
  { enabled :: Bool
  , definitions :: [SettingsSubmissionDefinition]
  }
  deriving (Generic, Eq, Show)

data SettingsSubmissionDefinition = SettingsSubmissionDefinition
  { sId :: String
  , name :: String
  , description :: String
  , exports :: [SettingsSubmissionExport]
  , target :: SettingsSubmissionTarget
  , connectOnSubmit :: Bool
  {- ^ when the target needs an OAuth connection the user does not have yet, submitting starts the connection and
  submits once connected (otherwise the user is told to connect in the profile first)
  -}
  }
  deriving (Generic, Eq, Show)

data SettingsSubmissionExport = SettingsSubmissionExport
  { id :: String
  , version :: String
  , formatName :: String
  , madmpMetadata :: Bool
  }
  deriving (Generic, Eq, Show)

data SettingsSubmissionTarget
  = HttpSubmissionTarget
      { props :: [String]
      , request :: SettingsSubmissionServiceRequest
      , oauth :: Maybe SettingsSubmissionOAuth
      }
  | ZenodoSubmissionTarget
      { repository :: ZenodoRepository
      , resourceType :: String
      , licenseId :: String
      , accessLevel :: String
      , community :: Maybe String
      }
  deriving (Generic, Eq, Show)

-- An optional OAuth 2.0 authorization (code flow with PKCE) of an HTTP target: each user connects their account once and
-- the request can use the access token as ${accessToken}
data SettingsSubmissionOAuth = SettingsSubmissionOAuth
  { authorizeUrl :: String
  , tokenUrl :: String
  , clientId :: String
  , clientSecret :: String
  , scopes :: [String]
  }
  deriving (Generic, Eq, Show)

data ZenodoRepository
  = SandboxZenodoRepository
  | ProductionZenodoRepository
  deriving (Generic, Eq, Show, Read, Ord, Enum, Bounded)

-- OAuth applications registered in Zenodo (one per repository), used to connect the accounts of the users
data SettingsZenodo = SettingsZenodo
  { sandbox :: SettingsZenodoRepository
  , production :: SettingsZenodoRepository
  }
  deriving (Generic, Eq, Show)

data SettingsZenodoRepository = SettingsZenodoRepository
  { enabled :: Bool
  , clientId :: String
  , clientSecret :: String
  }
  deriving (Generic, Eq, Show)

data SettingsSubmissionServiceRequest = SettingsSubmissionServiceRequest
  { method :: String
  , url :: String
  , headers :: M.Map String String
  , multipart :: SettingsSubmissionServiceRequestMultipart
  }
  deriving (Generic, Eq, Show)

data SettingsSubmissionServiceRequestMultipart = SettingsSubmissionServiceRequestMultipart
  { enabled :: Bool
  , fileName :: String
  }
  deriving (Generic, Eq, Show)
