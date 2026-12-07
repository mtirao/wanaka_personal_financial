-- | Request/response shapes for behavioral spending nudges and North Star savings goals.
module NudgeDTO
  ( nudgeOutcomes,
    resolveOutcomes,
    NudgeTriggerTime (..),
    RiskClusterDTO (..),
    NudgeGoalDTO (..),
    UpsertNudgeGoalRequest (..),
    NudgePredictionDTO (..),
    NudgeLogDTO (..),
    ResolveNudgeRequest (..),
    NudgeStatsDTO (..),
    NudgeDashboardDTO (..),
  )
where

import Data.Aeson
import Data.OpenApi (ToSchema (..), genericDeclareNamedSchema)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.UUID (UUID)
import GHC.Generics (Generic)

import JsonOptions (jsonOptions, schemaOptions)

nudgeOutcomes :: [Text]
nudgeOutcomes = ["pending", "avoided", "spent", "dismissed"]

resolveOutcomes :: [Text]
resolveOutcomes = ["avoided", "spent", "dismissed"]

-- | Weekly recurring local notification trigger time (30 minutes before peak vulnerability).
data NudgeTriggerTime = NudgeTriggerTime
  { day :: Text,
    hour :: Int,
    minute :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NudgeTriggerTime where toJSON = genericToJSON jsonOptions

instance FromJSON NudgeTriggerTime where parseJSON = genericParseJSON jsonOptions

instance ToSchema NudgeTriggerTime where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | One (dayOfWeek, category, hour) spending cluster ranked by vulnerabilityScore.
data RiskClusterDTO = RiskClusterDTO
  { day :: Text,
    category :: Text,
    hour :: Int,
    transactionCount :: Int,
    totalSpent :: Scientific,
    averageSpent :: Scientific,
    vulnerabilityScore :: Double
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON RiskClusterDTO where toJSON = genericToJSON jsonOptions

instance FromJSON RiskClusterDTO where parseJSON = genericParseJSON jsonOptions

instance ToSchema RiskClusterDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | The user's North Star savings goal, rescued cash total, and nudge settings.
data NudgeGoalDTO = NudgeGoalDTO
  { goalName :: Text,
    targetAmount :: Scientific,
    currentAmount :: Scientific,
    rescuedCashTotal :: Scientific,
    currency :: Text,
    targetCategories :: [Text],
    notificationsEnabled :: Bool,
    progressPct :: Int,
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NudgeGoalDTO where toJSON = genericToJSON jsonOptions

instance ToSchema NudgeGoalDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | Create or replace the user's North Star savings goal and nudge settings.
data UpsertNudgeGoalRequest = UpsertNudgeGoalRequest
  { goalName :: Text,
    targetAmount :: Scientific,
    currentAmount :: Maybe Scientific,
    currency :: Text,
    targetCategories :: Maybe [Text],
    notificationsEnabled :: Maybe Bool
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON UpsertNudgeGoalRequest where
  parseJSON = withObject "UpsertNudgeGoalRequest" $ \o ->
    UpsertNudgeGoalRequest
      <$> o .: "goalName"
      <*> o .: "targetAmount"
      <*> o .:? "currentAmount"
      <*> o .: "currency"
      <*> o .:? "targetCategories"
      <*> o .:? "notificationsEnabled"

instance ToSchema UpsertNudgeGoalRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | Output of running predictive behavioral analysis over the user's recent expenses.
data NudgePredictionDTO = NudgePredictionDTO
  { loggedNudgeId :: UUID,
    calculatedAt :: UTCTime,
    currency :: Text,
    analyzedExpensesCount :: Int,
    criticalDay :: Text,
    criticalCategory :: Text,
    averageCriticalHour :: Int,
    vulnerabilityScore :: Double,
    estimatedSavings :: Scientific,
    triggerTime :: NudgeTriggerTime,
    suggestedMessage :: Text,
    topClusters :: [RiskClusterDTO],
    missingRates :: [Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NudgePredictionDTO where toJSON = genericToJSON jsonOptions

instance ToSchema NudgePredictionDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | One logged behavioral nudge and its outcome.
data NudgeLogDTO = NudgeLogDTO
  { key :: UUID,
    criticalDay :: Text,
    criticalCategory :: Text,
    criticalHour :: Int,
    triggerTime :: NudgeTriggerTime,
    vulnerabilityScore :: Double,
    nudgeMessage :: Text,
    estimatedSaved :: Scientific,
    currency :: Text,
    outcome :: Text,
    actualSaved :: Maybe Scientific,
    createdAt :: UTCTime,
    resolvedAt :: Maybe UTCTime
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NudgeLogDTO where toJSON = genericToJSON jsonOptions

instance ToSchema NudgeLogDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | Mark a pending nudge as avoided, spent, or dismissed.
data ResolveNudgeRequest = ResolveNudgeRequest
  { outcome :: Text,
    actualSaved :: Maybe Scientific
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ResolveNudgeRequest where
  parseJSON = withObject "ResolveNudgeRequest" $ \o ->
    ResolveNudgeRequest
      <$> o .: "outcome"
      <*> o .:? "actualSaved"

instance ToSchema ResolveNudgeRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | Aggregate behavioral efficacy metrics across the user's logged nudges.
data NudgeStatsDTO = NudgeStatsDTO
  { totalNudges :: Int,
    pendingCount :: Int,
    avoidedCount :: Int,
    spentCount :: Int,
    dismissedCount :: Int,
    avoidanceRatePct :: Int,
    rescuedCashTotal :: Scientific,
    currency :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NudgeStatsDTO where toJSON = genericToJSON jsonOptions

instance ToSchema NudgeStatsDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | Full Nudges dashboard payload.
data NudgeDashboardDTO = NudgeDashboardDTO
  { goal :: Maybe NudgeGoalDTO,
    stats :: NudgeStatsDTO,
    recentNudges :: [NudgeLogDTO]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NudgeDashboardDTO where toJSON = genericToJSON jsonOptions

instance ToSchema NudgeDashboardDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions
