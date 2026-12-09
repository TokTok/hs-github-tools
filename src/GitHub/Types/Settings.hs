{-# LANGUAGE TemplateHaskell #-}
module GitHub.Types.Settings
  ( ActionsPolicy (..)
  , ActionsPolicies (..)
  , Label (..)
  , Ruleset (..)
  , RepoSettings (..)
  , Team (..)
  , TeamMembership (..)
  , OrgSettings (..)
  ) where

import           Data.Aeson          (Value)
import           Data.Aeson.TH       (Options (fieldLabelModifier, omitNothingFields),
                                      defaultOptions, deriveJSON)
import           Data.HashMap.Strict (HashMap)
import           Data.Text           (Text)
import           Data.Vector         (Vector)
import           Text.Casing         (camel, quietSnake)

data Label = Label
  { labelName        :: Maybe Text
  , labelDescription :: Maybe Text
  , labelColor       :: Text
  } deriving (Show, Eq)
$(deriveJSON defaultOptions{fieldLabelModifier = quietSnake . drop (length "Label")} ''Label)

data Ruleset = Ruleset
  { rulesetId                   :: Maybe Int
  , rulesetName                 :: Maybe Text
  , rulesetTarget               :: Text
  , rulesetSourceType           :: Maybe Text
  , rulesetSource               :: Maybe Text
  , rulesetEnforcement          :: Text
  , rulesetNodeId               :: Maybe Text
  , rulesetConditions           :: Maybe (HashMap Text Value)
  , rulesetRules                :: Maybe [HashMap Text Value]
  , rulesetCreatedAt            :: Maybe Text
  , rulesetUpdatedAt            :: Maybe Text
  , rulesetBypassActors         :: Maybe [HashMap Text Value]
  , rulesetCurrentUserCanBypass :: Maybe Text
  , rulesetLinks                :: Maybe (HashMap Text Value)
  } deriving (Show)
$(deriveJSON defaultOptions{fieldLabelModifier = quietSnake . drop (length "Ruleset")} ''Ruleset)

data RepoSettings = RepoSettings
  { repoSettingsEditRepo :: Value
  , repoSettingsBranches :: Maybe (HashMap Text Value)
  , repoSettingsRulesets :: Maybe (HashMap Text Ruleset)
  , repoSettingsLabels   :: HashMap Text Label
  } deriving (Show)
$(deriveJSON defaultOptions{fieldLabelModifier = camel . drop (length "RepoSettings")} ''RepoSettings)

data Team = Team
  { teamId                  :: Maybe Int
  , teamName                :: Maybe Text
  , teamDescription         :: Maybe Text
  , teamPrivacy             :: Maybe Text
  , teamNotificationSetting :: Maybe Text
  , teamParent              :: Maybe Team
  , teamParentTeamId        :: Maybe Int
  , teamPermission          :: Maybe Text
  , teamMembers             :: Maybe (HashMap Text Text)
  } deriving (Show)
$(deriveJSON defaultOptions{fieldLabelModifier = quietSnake . drop (length "Team")} ''Team)

newtype TeamMembership = TeamMembership
  { teamMembershipRole     :: Text
  } deriving (Show)
$(deriveJSON defaultOptions{fieldLabelModifier = quietSnake . drop (length "TeamMembership")} ''TeamMembership)

-- | https://docs.github.com/en/rest/actions/policies
data ActionsPolicy = ActionsPolicy
  { actionsPolicyId          :: Maybe Int
  , actionsPolicyName        :: Maybe Text
  , actionsPolicyEnforcement :: Text
  , actionsPolicyConditions  :: Maybe (HashMap Text Value)
  , actionsPolicyRules       :: Maybe [HashMap Text Value]
  } deriving (Show)
-- The API refuses nulls, but needs empty lists: @workflow_path@ has a required
-- @exclude@.
$(deriveJSON defaultOptions{fieldLabelModifier = quietSnake . drop (length "ActionsPolicy"), omitNothingFields = True} ''ActionsPolicy)

-- | An org's Actions policies, as the list request gives them.
data ActionsPolicies = ActionsPolicies
  { actionsPoliciesTotalCount :: Int
  , actionsPoliciesPolicies   :: Vector ActionsPolicy
  } deriving (Show)
$(deriveJSON defaultOptions{fieldLabelModifier = quietSnake . drop (length "ActionsPolicies")} ''ActionsPolicies)

data OrgSettings = OrgSettings
  { orgSettingsEditOrg         :: Value
    -- ^ https://docs.github.com/en/rest/orgs/orgs?apiVersion=2022-11-28#update-an-organization
  , orgSettingsLogin           :: Text
  , orgSettingsTeams           :: HashMap Text Team
  , orgSettingsActionsPolicies :: Maybe (HashMap Text ActionsPolicy)
  } deriving (Show)
$(deriveJSON defaultOptions{fieldLabelModifier = camel . drop (length "OrgSettings")} ''OrgSettings)
