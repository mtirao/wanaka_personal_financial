-- | The user's profile. JSON keys are lowercase (@firstname@, @cellphone@ …),
-- as wanaka_profiles had them; every field is a string, empty = not set.
module ProfileDTO (ProfileDTO (..)) where

import Data.Aeson
import qualified Data.Char as Char
import Data.OpenApi (ToSchema (..), defaultSchemaOptions, genericDeclareNamedSchema)
import qualified Data.OpenApi as OA
import Data.Text (Text)
import GHC.Generics (Generic)

data ProfileDTO = ProfileDTO
  { firstName :: Text,
    lastName :: Text,
    email :: Text,
    cellPhone :: Text,
    phone :: Text,
    gender :: Text,
    address :: Text,
    city :: Text
  }
  deriving stock (Eq, Show, Generic)

lowercase :: Options
lowercase = defaultOptions {fieldLabelModifier = fmap Char.toLower}

instance ToJSON ProfileDTO where
  toJSON = genericToJSON lowercase

-- | All 8 keys are required strings (400 INVALID_REQUEST_BODY otherwise).
instance FromJSON ProfileDTO where
  parseJSON = genericParseJSON lowercase

instance ToSchema ProfileDTO where
  declareNamedSchema = genericDeclareNamedSchema defaultSchemaOptions {OA.fieldLabelModifier = fmap Char.toLower}
