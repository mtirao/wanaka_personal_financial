{-# LANGUAGE ScopedTypeVariables #-}

-- | Investor profile (risk assessment) payloads, ported from wanaka_investor_profile
-- with camelCase keys and snake_case enum values like the rest of this API.
module InvestorProfileDTO
  ( ExperienceLevel (..),
    MarketDropReaction (..),
    RiskTier (..),
    TextEnum (..),
    FinancialCapacity (..),
    RiskTolerance (..),
    AllocationTarget (..),
    AssessmentRequest (..),
    InvestorProfileDTO (..),
  )
where

import Control.Lens ((&), (?~))
import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.OpenApi (NamedSchema (..), OpenApiType (..), ToSchema (..), enum_, genericDeclareNamedSchema, type_)
import Data.Proxy (Proxy (..))
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import GHC.Generics (Generic)

import JsonOptions (jsonOptions, schemaOptions)

-- | Enums stored and sent as fixed snake_case strings.
class (Bounded a, Enum a, Eq a) => TextEnum a where
  toText :: a -> Text
  fromText :: Text -> Maybe a
  fromText t = lookup t [(toText x, x) | x <- [minBound .. maxBound]]

enumToJSON :: (TextEnum a) => a -> Value
enumToJSON = String . toText

enumParseJSON :: forall a. (TextEnum a) => String -> Value -> Parser a
enumParseJSON name = withText name $ \t -> maybe (fail (name <> " must be one of: " <> allowed)) pure (fromText t)
  where
    allowed = T.unpack (T.intercalate ", " (map toText [minBound .. maxBound :: a]))

enumSchema :: forall a. (TextEnum a) => Text -> Proxy a -> NamedSchema
enumSchema name _ =
  NamedSchema (Just name) $
    mempty & type_ ?~ OpenApiString & enum_ ?~ map (String . toText) [minBound .. maxBound :: a]

data ExperienceLevel = Beginner | Intermediate | Advanced
  deriving stock (Show, Eq, Bounded, Enum, Generic)

instance TextEnum ExperienceLevel where
  toText = \case
    Beginner -> "beginner"
    Intermediate -> "intermediate"
    Advanced -> "advanced"

-- | "If your investments dropped 20% in a month, you would…"
data MarketDropReaction = SellEverything | SellSome | Hold | BuyMore
  deriving stock (Show, Eq, Bounded, Enum, Generic)

instance TextEnum MarketDropReaction where
  toText = \case
    SellEverything -> "sell_everything"
    SellSome -> "sell_some"
    Hold -> "hold"
    BuyMore -> "buy_more"

data RiskTier = Conservative | Moderate | Balanced | Growth | Aggressive
  deriving stock (Show, Eq, Ord, Bounded, Enum, Generic)

instance TextEnum RiskTier where
  toText = \case
    Conservative -> "conservative"
    Moderate -> "moderate"
    Balanced -> "balanced"
    Growth -> "growth"
    Aggressive -> "aggressive"

instance ToJSON ExperienceLevel where toJSON = enumToJSON

instance FromJSON ExperienceLevel where parseJSON = enumParseJSON "experienceLevel"

instance ToSchema ExperienceLevel where declareNamedSchema = pure . enumSchema "ExperienceLevel"

instance ToJSON MarketDropReaction where toJSON = enumToJSON

instance FromJSON MarketDropReaction where parseJSON = enumParseJSON "marketDropReaction"

instance ToSchema MarketDropReaction where declareNamedSchema = pure . enumSchema "MarketDropReaction"

instance ToJSON RiskTier where toJSON = enumToJSON

instance FromJSON RiskTier where parseJSON = enumParseJSON "riskTier"

instance ToSchema RiskTier where declareNamedSchema = pure . enumSchema "RiskTier"

-- | Objective side: how much risk the user can afford.
data FinancialCapacity = FinancialCapacity
  { timeHorizonYears :: Int, -- ^ 1..60
    emergencyFundMonths :: Int, -- ^ months of expenses saved, 0..120
    investableAmount :: Scientific, -- ^ > 0, in 'currency'
    monthlyContribution :: Scientific, -- ^ >= 0, in 'currency'
    currency :: Text
  }
  deriving stock (Eq, Show, Generic)

-- | Subjective side: how much risk the user is willing to take.
data RiskTolerance = RiskTolerance
  { experienceLevel :: ExperienceLevel,
    maxAcceptableLossPct :: Int, -- ^ 0..100
    marketDropReaction :: MarketDropReaction,
    esgPreference :: Bool
  }
  deriving stock (Eq, Show, Generic)

-- | Target split in whole percent; always sums to 100.
data AllocationTarget = AllocationTarget
  { equitiesPct :: Int,
    fixedIncomePct :: Int,
    alternativesPct :: Int,
    cashPct :: Int
  }
  deriving stock (Show, Eq, Generic)

-- | PUT body: the answers to score.
data AssessmentRequest = AssessmentRequest
  { capacity :: FinancialCapacity,
    tolerance :: RiskTolerance
  }
  deriving stock (Eq, Show, Generic)

data InvestorProfileDTO = InvestorProfileDTO
  { capacity :: FinancialCapacity,
    tolerance :: RiskTolerance,
    capacityScore :: Int, -- ^ 0..100
    toleranceScore :: Int, -- ^ 0..100
    riskScore :: Int, -- ^ min capacityScore toleranceScore
    riskTier :: RiskTier,
    targetAllocation :: AllocationTarget,
    createdAt :: UTCTime,
    updatedAt :: UTCTime, -- ^ last assessment
    reviewDueAt :: UTCTime, -- ^ one year after updatedAt; reassess before then
    reviewRequired :: Bool -- ^ reviewDueAt has passed: new information is refused (403) until reassessed
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON FinancialCapacity where toJSON = genericToJSON jsonOptions

instance FromJSON FinancialCapacity where parseJSON = genericParseJSON jsonOptions

instance ToSchema FinancialCapacity where declareNamedSchema = genericDeclareNamedSchema schemaOptions

instance ToJSON RiskTolerance where toJSON = genericToJSON jsonOptions

instance FromJSON RiskTolerance where parseJSON = genericParseJSON jsonOptions

instance ToSchema RiskTolerance where declareNamedSchema = genericDeclareNamedSchema schemaOptions

instance ToJSON AllocationTarget where toJSON = genericToJSON jsonOptions

instance ToSchema AllocationTarget where declareNamedSchema = genericDeclareNamedSchema schemaOptions

instance FromJSON AssessmentRequest where parseJSON = genericParseJSON jsonOptions

instance ToSchema AssessmentRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

instance ToJSON InvestorProfileDTO where toJSON = genericToJSON jsonOptions

instance ToSchema InvestorProfileDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions
