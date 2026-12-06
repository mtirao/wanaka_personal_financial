-- | Exchange rates as the React app reads them (@GET /api/fx/rates@).
module FxDTO (FxRates (..)) where

import Data.Aeson
import Data.Map.Strict (Map)
import Data.OpenApi (ToSchema (..), genericDeclareNamedSchema)
import Data.Text (Text)
import Data.Time (Day)
import GHC.Generics (Generic)

import JsonOptions (jsonOptions, schemaOptions)

-- | @rates[X]@ = units of X per 1 @base@.
data FxRates = FxRates
  { base :: Text,
    asOf :: Day,
    source :: Text,
    rates :: Map Text Double
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON FxRates where toJSON = genericToJSON jsonOptions

instance ToSchema FxRates where declareNamedSchema = genericDeclareNamedSchema schemaOptions
