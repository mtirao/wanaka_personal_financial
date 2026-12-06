-- | Assets and debts ("holdings") and their dated valuations.
module HoldingDTO
  ( HoldingKind (..),
    kindToText,
    kindFromText,
    ownedCategories,
    debtCategories,
    categoriesFor,
    AssetDTO (..),
    CreateAssetRequest (..),
    UpdateAssetRequest (..),
    PatchAssetRequest (..),
    ValuationDTO (..),
    ValuationRequest (..),
    PatchValuationRequest (..),
  )
where

import Control.Lens ((&), (?~))
import Data.Aeson
import Data.OpenApi (NamedSchema (..), OpenApiType (..), ToParamSchema (..), ToSchema (..), enum_, genericDeclareNamedSchema, type_)
import Data.Proxy (Proxy (..))
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (Day, UTCTime)
import Data.UUID (UUID)
import GHC.Generics (Generic)
import Web.HttpApiData (FromHttpApiData (..))

import JsonOptions (jsonOptions, schemaOptions)

-- | What you own (@asset@) or owe (@liability@). Liability values are positive amounts owed.
data HoldingKind = KindAsset | KindLiability
  deriving stock (Eq, Show, Generic)

kindToText :: HoldingKind -> Text
kindToText KindAsset = "asset"
kindToText KindLiability = "liability"

kindFromText :: Text -> Maybe HoldingKind
kindFromText "asset" = Just KindAsset
kindFromText "liability" = Just KindLiability
kindFromText _ = Nothing

instance ToJSON HoldingKind where
  toJSON = String . kindToText

instance FromJSON HoldingKind where
  parseJSON = withText "HoldingKind" $ maybe (fail "kind must be \"asset\" or \"liability\"") pure . kindFromText

instance ToSchema HoldingKind where
  declareNamedSchema _ = pure $ NamedSchema (Just "HoldingKind") (toParamSchema (Proxy :: Proxy HoldingKind))

instance ToParamSchema HoldingKind where
  toParamSchema _ = mempty & type_ ?~ OpenApiString & enum_ ?~ ["asset", "liability"]

instance FromHttpApiData HoldingKind where
  parseQueryParam = maybe (Left "kind must be asset or liability") Right . kindFromText

ownedCategories, debtCategories :: [Text]
ownedCategories = ["cash", "bank_account", "equity", "crypto", "retirement", "real_estate", "vehicle", "other"]
debtCategories = ["mortgage", "car_loan", "personal_loan", "credit_card", "student_loan", "other_debt"]

categoriesFor :: HoldingKind -> [Text]
categoriesFor KindAsset = ownedCategories
categoriesFor KindLiability = debtCategories

-- | An asset or debt with its current value denormalized from the valuations:
-- the one with the latest @valuedAt@ (ties: latest created), and the one before it.
data AssetDTO = AssetDTO
  { key :: UUID,
    kind :: HoldingKind,
    name :: Text,
    category :: Text,
    currency :: Text,
    notes :: Maybe Text,
    createdAt :: UTCTime,
    updatedAt :: UTCTime,
    currentValue :: Scientific,
    currentValueDate :: Day,
    previousValue :: Maybe Scientific
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AssetDTO where toJSON = genericToJSON jsonOptions

instance ToSchema AssetDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | Creating an item also records its first valuation.
data CreateAssetRequest = CreateAssetRequest
  { kind :: HoldingKind,
    name :: Text,
    category :: Text,
    currency :: Text,
    notes :: Maybe Text,
    value :: Scientific,
    valuedAt :: Day
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON CreateAssetRequest where parseJSON = genericParseJSON jsonOptions

instance ToSchema CreateAssetRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | Kind and currency are fixed at creation (the history is recorded in that currency).
data UpdateAssetRequest = UpdateAssetRequest
  { name :: Text,
    category :: Text,
    notes :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON UpdateAssetRequest where parseJSON = genericParseJSON jsonOptions

instance ToSchema UpdateAssetRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | PATCH body: only the fields present change. For @notes@, a missing key
-- keeps the current value and @null@ clears it.
data PatchAssetRequest = PatchAssetRequest
  { name :: Maybe Text,
    category :: Maybe Text,
    notes :: Maybe (Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON PatchAssetRequest where
  parseJSON = withObject "PatchAssetRequest" $ \o ->
    PatchAssetRequest <$> o .:? "name" <*> o .:? "category" <*> o .:! "notes"

instance ToSchema PatchAssetRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data ValuationDTO = ValuationDTO
  { key :: UUID,
    assetId :: UUID,
    value :: Scientific,
    valuedAt :: Day,
    note :: Maybe Text,
    createdAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ValuationDTO where toJSON = genericToJSON jsonOptions

instance ToSchema ValuationDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data ValuationRequest = ValuationRequest
  { value :: Scientific,
    valuedAt :: Day,
    note :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ValuationRequest where parseJSON = genericParseJSON jsonOptions

instance ToSchema ValuationRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | PATCH body for a valuation: only the fields present change (@note: null@ clears it).
data PatchValuationRequest = PatchValuationRequest
  { value :: Maybe Scientific,
    valuedAt :: Maybe Day,
    note :: Maybe (Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON PatchValuationRequest where
  parseJSON = withObject "PatchValuationRequest" $ \o ->
    PatchValuationRequest <$> o .:? "value" <*> o .:? "valuedAt" <*> o .:! "note"

instance ToSchema PatchValuationRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions
