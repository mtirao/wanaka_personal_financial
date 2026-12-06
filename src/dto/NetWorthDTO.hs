-- | The net-worth summary (@GET /api/net-worth@): the React app's
-- @NetWorthSummary@ in @features/net-worth/api.ts@.
module NetWorthDTO (NetWorthSummary (..), CategoryTotal (..), NetWorthPoint (..), FxInfo (..)) where

import Data.Aeson
import Data.OpenApi (ToSchema (..), genericDeclareNamedSchema)
import Data.Text (Text)
import Data.Time (Day)
import GHC.Generics (Generic)

import HoldingDTO (HoldingKind)
import JsonOptions (jsonOptions, schemaOptions)

data NetWorthSummary = NetWorthSummary
  { currency :: Text,
    asOf :: Maybe Day, -- ^ latest valuation date; null when there are none
    totalAssets :: Double,
    totalLiabilities :: Double,
    netWorth :: Double,
    assetCount :: Int,
    liabilityCount :: Int,
    byCategory :: [CategoryTotal], -- ^ largest value first
    history :: [NetWorthPoint], -- ^ oldest first
    missingRates :: [Text], -- ^ currencies without a rate; their items are left out
    fx :: FxInfo
  }
  deriving stock (Eq, Show, Generic)

data CategoryTotal = CategoryTotal
  { kind :: HoldingKind,
    category :: Text,
    value :: Double,
    count :: Int
  }
  deriving stock (Eq, Show, Generic)

data NetWorthPoint = NetWorthPoint
  { date :: Day,
    assets :: Double,
    liabilities :: Double,
    netWorth :: Double
  }
  deriving stock (Eq, Show, Generic)

data FxInfo = FxInfo {asOf :: Day, source :: Text}
  deriving stock (Eq, Show, Generic)

instance ToJSON NetWorthSummary where toJSON = genericToJSON jsonOptions

instance ToJSON CategoryTotal where toJSON = genericToJSON jsonOptions

instance ToJSON NetWorthPoint where toJSON = genericToJSON jsonOptions

instance ToJSON FxInfo where toJSON = genericToJSON jsonOptions

instance ToSchema NetWorthSummary where declareNamedSchema = genericDeclareNamedSchema schemaOptions

instance ToSchema CategoryTotal where declareNamedSchema = genericDeclareNamedSchema schemaOptions

instance ToSchema NetWorthPoint where declareNamedSchema = genericDeclareNamedSchema schemaOptions

instance ToSchema FxInfo where declareNamedSchema = genericDeclareNamedSchema schemaOptions
