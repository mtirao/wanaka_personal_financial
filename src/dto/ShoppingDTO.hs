{-# LANGUAGE ScopedTypeVariables #-}

-- | DTOs for stores, reusable products, shopping lists, list items, and
-- cross-store price comparisons.
module ShoppingDTO
  ( PricingUnit (..),
    ShoppingListStatus (..),
    StoreDTO (..),
    StoreRequest (..),
    PatchStoreRequest (..),
    ProductDTO (..),
    ProductRequest (..),
    PatchProductRequest (..),
    ShoppingListItemDTO (..),
    CreateShoppingItemRequest (..),
    UpdateShoppingItemRequest (..),
    PatchShoppingItemRequest (..),
    ShoppingListSummaryDTO (..),
    ShoppingListDetailDTO (..),
    CreateShoppingListRequest (..),
    UpdateShoppingListRequest (..),
    PatchShoppingListRequest (..),
    PriceObservationDTO (..),
    StorePriceSummaryDTO (..),
    ProductPriceComparisonDTO (..),
  )
where

import Control.Lens ((&), (?~))
import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.OpenApi
  ( NamedSchema (..),
    OpenApiType (..),
    Schema,
    ToParamSchema (..),
    ToSchema (..),
    enum_,
    genericDeclareNamedSchema,
    type_,
  )
import Data.Proxy (Proxy (..))
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, UTCTime)
import Data.UUID (UUID)
import GHC.Generics (Generic)
import Web.HttpApiData (FromHttpApiData (..))

import InvestorProfileDTO (TextEnum (..))
import JsonOptions (jsonOptions, schemaOptions)
import NetWorthDTO (FxInfo)

-- | Unit used to price an item (countable @unit@ or weight @kg|g|lb|oz@).
data PricingUnit = UnitEach | UnitKg | UnitG | UnitLb | UnitOz
  deriving stock (Show, Eq, Ord, Bounded, Enum, Generic)

instance TextEnum PricingUnit where
  toText = \case
    UnitEach -> "unit"
    UnitKg -> "kg"
    UnitG -> "g"
    UnitLb -> "lb"
    UnitOz -> "oz"

-- | Lifecycle state of a shopping list.
data ShoppingListStatus = ListOpen | ListCompleted
  deriving stock (Show, Eq, Ord, Bounded, Enum, Generic)

instance TextEnum ShoppingListStatus where
  toText = \case
    ListOpen -> "open"
    ListCompleted -> "completed"

enumParse :: forall a. (TextEnum a) => String -> Value -> Parser a
enumParse name = withText name $ \t -> maybe (fail (name <> " must be one of: " <> allowed)) pure (fromText t)
  where
    allowed = T.unpack (T.intercalate ", " (map toText [minBound .. maxBound :: a]))

enumParamSchema :: forall a. (TextEnum a) => Proxy a -> Schema
enumParamSchema _ = mempty & type_ ?~ OpenApiString & enum_ ?~ map (String . toText) [minBound .. maxBound :: a]

instance ToJSON PricingUnit where toJSON = String . toText

instance FromJSON PricingUnit where parseJSON = enumParse "unit"

instance ToParamSchema PricingUnit where toParamSchema = enumParamSchema

instance ToSchema PricingUnit where
  declareNamedSchema p = pure $ NamedSchema (Just "PricingUnit") (toParamSchema p)

instance FromHttpApiData PricingUnit where
  parseQueryParam = maybe (Left "unit must be one of: unit, kg, g, lb, oz") Right . fromText

instance ToJSON ShoppingListStatus where toJSON = String . toText

instance FromJSON ShoppingListStatus where parseJSON = enumParse "status"

instance ToParamSchema ShoppingListStatus where toParamSchema = enumParamSchema

instance ToSchema ShoppingListStatus where
  declareNamedSchema p = pure $ NamedSchema (Just "ShoppingListStatus") (toParamSchema p)

instance FromHttpApiData ShoppingListStatus where
  parseQueryParam = maybe (Left "status must be open or completed") Right . fromText

-- ------------------------------------------------------------------ Stores

data StoreDTO = StoreDTO
  { key :: UUID,
    name :: Text,
    address :: Maybe Text,
    latitude :: Maybe Double,
    longitude :: Maybe Double,
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON StoreDTO where toJSON = genericToJSON jsonOptions

instance ToSchema StoreDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data StoreRequest = StoreRequest
  { name :: Text,
    address :: Maybe Text,
    latitude :: Maybe Double,
    longitude :: Maybe Double
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON StoreRequest where parseJSON = genericParseJSON jsonOptions

instance ToSchema StoreRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data PatchStoreRequest = PatchStoreRequest
  { name :: Maybe Text,
    address :: Maybe (Maybe Text),
    latitude :: Maybe (Maybe Double),
    longitude :: Maybe (Maybe Double)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON PatchStoreRequest where
  parseJSON = withObject "PatchStoreRequest" $ \o ->
    PatchStoreRequest
      <$> o .:? "name"
      <*> o .:! "address"
      <*> o .:! "latitude"
      <*> o .:! "longitude"

instance ToSchema PatchStoreRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- ---------------------------------------------------------------- Products

data ProductDTO = ProductDTO
  { key :: UUID,
    name :: Text,
    brand :: Maybe Text,
    presentation :: Maybe Text,
    defaultUnit :: PricingUnit,
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ProductDTO where toJSON = genericToJSON jsonOptions

instance ToSchema ProductDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data ProductRequest = ProductRequest
  { name :: Text,
    brand :: Maybe Text,
    presentation :: Maybe Text,
    defaultUnit :: PricingUnit
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ProductRequest where parseJSON = genericParseJSON jsonOptions

instance ToSchema ProductRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data PatchProductRequest = PatchProductRequest
  { name :: Maybe Text,
    brand :: Maybe (Maybe Text),
    presentation :: Maybe (Maybe Text),
    defaultUnit :: Maybe PricingUnit
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON PatchProductRequest where
  parseJSON = withObject "PatchProductRequest" $ \o ->
    PatchProductRequest
      <$> o .:? "name"
      <*> o .:! "brand"
      <*> o .:! "presentation"
      <*> o .:? "defaultUnit"

instance ToSchema PatchProductRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- ---------------------------------------------------------- Shopping Items

data ShoppingListItemDTO = ShoppingListItemDTO
  { key :: UUID,
    shoppingListId :: UUID,
    product :: ProductDTO,
    unit :: PricingUnit,
    quantity :: Scientific,
    unitPrice :: Maybe Scientific,
    totalPrice :: Maybe Scientific,
    purchased :: Bool,
    notes :: Maybe Text,
    position :: Int,
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ShoppingListItemDTO where toJSON = genericToJSON jsonOptions

instance ToSchema ShoppingListItemDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data CreateShoppingItemRequest = CreateShoppingItemRequest
  { productId :: UUID,
    unit :: Maybe PricingUnit,
    quantity :: Scientific,
    unitPrice :: Maybe Scientific,
    totalPrice :: Maybe Scientific,
    purchased :: Maybe Bool,
    notes :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON CreateShoppingItemRequest where parseJSON = genericParseJSON jsonOptions

instance ToSchema CreateShoppingItemRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data UpdateShoppingItemRequest = UpdateShoppingItemRequest
  { unit :: PricingUnit,
    quantity :: Scientific,
    unitPrice :: Maybe Scientific,
    totalPrice :: Maybe Scientific,
    purchased :: Bool,
    notes :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON UpdateShoppingItemRequest where parseJSON = genericParseJSON jsonOptions

instance ToSchema UpdateShoppingItemRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data PatchShoppingItemRequest = PatchShoppingItemRequest
  { unit :: Maybe PricingUnit,
    quantity :: Maybe Scientific,
    unitPrice :: Maybe (Maybe Scientific),
    totalPrice :: Maybe (Maybe Scientific),
    purchased :: Maybe Bool,
    notes :: Maybe (Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON PatchShoppingItemRequest where
  parseJSON = withObject "PatchShoppingItemRequest" $ \o ->
    PatchShoppingItemRequest
      <$> o .:? "unit"
      <*> o .:? "quantity"
      <*> o .:! "unitPrice"
      <*> o .:! "totalPrice"
      <*> o .:? "purchased"
      <*> o .:! "notes"

instance ToSchema PatchShoppingItemRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- ---------------------------------------------------------- Shopping Lists

data ShoppingListSummaryDTO = ShoppingListSummaryDTO
  { key :: UUID,
    store :: StoreDTO,
    title :: Maybe Text,
    shoppingDate :: Day,
    currency :: Text,
    category :: Text,
    status :: ShoppingListStatus,
    expenseId :: Maybe UUID,
    itemCount :: Int,
    purchasedCount :: Int,
    totalAmount :: Scientific,
    createdAt :: UTCTime,
    updatedAt :: UTCTime,
    completedAt :: Maybe UTCTime
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ShoppingListSummaryDTO where toJSON = genericToJSON jsonOptions

instance ToSchema ShoppingListSummaryDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data ShoppingListDetailDTO = ShoppingListDetailDTO
  { key :: UUID,
    store :: StoreDTO,
    title :: Maybe Text,
    shoppingDate :: Day,
    currency :: Text,
    category :: Text,
    status :: ShoppingListStatus,
    expenseId :: Maybe UUID,
    notes :: Maybe Text,
    itemCount :: Int,
    purchasedCount :: Int,
    totalAmount :: Scientific,
    items :: [ShoppingListItemDTO],
    createdAt :: UTCTime,
    updatedAt :: UTCTime,
    completedAt :: Maybe UTCTime
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ShoppingListDetailDTO where toJSON = genericToJSON jsonOptions

instance ToSchema ShoppingListDetailDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data CreateShoppingListRequest = CreateShoppingListRequest
  { storeId :: UUID,
    title :: Maybe Text,
    shoppingDate :: Day,
    currency :: Text,
    category :: Maybe Text,
    notes :: Maybe Text,
    items :: Maybe [CreateShoppingItemRequest]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON CreateShoppingListRequest where parseJSON = genericParseJSON jsonOptions

instance ToSchema CreateShoppingListRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data UpdateShoppingListRequest = UpdateShoppingListRequest
  { storeId :: UUID,
    title :: Maybe Text,
    shoppingDate :: Day,
    currency :: Text,
    category :: Text,
    notes :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON UpdateShoppingListRequest where parseJSON = genericParseJSON jsonOptions

instance ToSchema UpdateShoppingListRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data PatchShoppingListRequest = PatchShoppingListRequest
  { storeId :: Maybe UUID,
    title :: Maybe (Maybe Text),
    shoppingDate :: Maybe Day,
    currency :: Maybe Text,
    category :: Maybe Text,
    notes :: Maybe (Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON PatchShoppingListRequest where
  parseJSON = withObject "PatchShoppingListRequest" $ \o ->
    PatchShoppingListRequest
      <$> o .:? "storeId"
      <*> o .:! "title"
      <*> o .:? "shoppingDate"
      <*> o .:? "currency"
      <*> o .:? "category"
      <*> o .:! "notes"

instance ToSchema PatchShoppingListRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- -------------------------------------------------------- Price Comparison

data PriceObservationDTO = PriceObservationDTO
  { shoppingListId :: UUID,
    date :: Day,
    unit :: PricingUnit,
    quantity :: Scientific,
    unitPrice :: Scientific,
    totalPrice :: Scientific,
    currency :: Text,
    normalizedUnitPrice :: Double
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON PriceObservationDTO where toJSON = genericToJSON jsonOptions

instance ToSchema PriceObservationDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data StorePriceSummaryDTO = StorePriceSummaryDTO
  { store :: StoreDTO,
    latestNormalizedPrice :: Double,
    minNormalizedPrice :: Double,
    avgNormalizedPrice :: Double,
    observationCount :: Int,
    lastPurchasedAt :: Day,
    latestUnit :: PricingUnit,
    latestUnitPrice :: Scientific,
    latestCurrency :: Text,
    observations :: [PriceObservationDTO]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON StorePriceSummaryDTO where toJSON = genericToJSON jsonOptions

instance ToSchema StorePriceSummaryDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

data ProductPriceComparisonDTO = ProductPriceComparisonDTO
  { product :: ProductDTO,
    currency :: Text,
    normalizedUnit :: Text, -- ^ "kg" for weight-priced items, "unit" for countable items
    cheapestStoreId :: Maybe UUID,
    stores :: [StorePriceSummaryDTO], -- ^ cheapest latestNormalizedPrice first
    missingRates :: [Text],
    fx :: FxInfo
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ProductPriceComparisonDTO where toJSON = genericToJSON jsonOptions

instance ToSchema ProductPriceComparisonDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions
