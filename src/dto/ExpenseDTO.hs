-- | Day-to-day spending.
module ExpenseDTO (expenseCategories, ExpenseDTO (..), ExpenseRequest (..), PatchExpenseRequest (..)) where

import Data.Aeson
import Data.OpenApi (ToSchema (..), genericDeclareNamedSchema)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (Day, UTCTime)
import Data.UUID (UUID)
import GHC.Generics (Generic)

import JsonOptions (jsonOptions, schemaOptions)

expenseCategories :: [Text]
expenseCategories =
  [ "groceries", "dining", "transportation", "entertainment", "fitness", "housing",
    "utilities", "health", "shopping", "education", "travel", "other"
  ]

data ExpenseDTO = ExpenseDTO
  { key :: UUID,
    date :: Day,
    amount :: Scientific,
    currency :: Text,
    category :: Text,
    description :: Maybe Text,
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ExpenseDTO where toJSON = genericToJSON jsonOptions

instance ToSchema ExpenseDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | Body for create and update (update replaces every field).
data ExpenseRequest = ExpenseRequest
  { date :: Day,
    amount :: Scientific,
    currency :: Text,
    category :: Text,
    description :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ExpenseRequest where parseJSON = genericParseJSON jsonOptions

instance ToSchema ExpenseRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | PATCH body: only the fields present change (@description: null@ clears it).
data PatchExpenseRequest = PatchExpenseRequest
  { date :: Maybe Day,
    amount :: Maybe Scientific,
    currency :: Maybe Text,
    category :: Maybe Text,
    description :: Maybe (Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON PatchExpenseRequest where
  parseJSON = withObject "PatchExpenseRequest" $ \o ->
    PatchExpenseRequest
      <$> o .:? "date"
      <*> o .:? "amount"
      <*> o .:? "currency"
      <*> o .:? "category"
      <*> o .:! "description"

instance ToSchema PatchExpenseRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions
