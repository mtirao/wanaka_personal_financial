-- | Per-user settings. Today: the base currency all totals are converted into.
module PreferencesDTO (Preferences (..), PatchPreferencesRequest (..), defaultPreferences) where

import Data.Aeson
import Data.OpenApi (ToSchema (..), genericDeclareNamedSchema)
import Data.Text (Text)
import GHC.Generics (Generic)

import JsonOptions (schemaOptions)

-- | Response and PUT body (PUT replaces all preferences).
newtype Preferences = Preferences {baseCurrency :: Text}
  deriving stock (Eq, Show, Generic)

instance ToJSON Preferences where
  toJSON p = object ["baseCurrency" .= p.baseCurrency]

instance FromJSON Preferences where
  parseJSON = withObject "Preferences" $ \o -> Preferences <$> o .: "baseCurrency"

instance ToSchema Preferences where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | PATCH body: only the fields present change.
newtype PatchPreferencesRequest = PatchPreferencesRequest {baseCurrency :: Maybe Text}
  deriving stock (Eq, Show, Generic)

instance FromJSON PatchPreferencesRequest where
  parseJSON = withObject "PatchPreferencesRequest" $ \o -> PatchPreferencesRequest <$> o .:? "baseCurrency"

instance ToSchema PatchPreferencesRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | What a user who never saved preferences gets.
defaultPreferences :: Preferences
defaultPreferences = Preferences {baseCurrency = "USD"}
