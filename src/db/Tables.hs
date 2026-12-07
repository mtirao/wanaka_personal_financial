{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}

-- | Rel8 schemas for the tables in db/schema.sql.
module Tables
  ( Asset (..),
    assetSchema,
    Valuation (..),
    valuationSchema,
    Expense (..),
    expenseSchema,
    Preference (..),
    preferenceSchema,
    User (..),
    userSchema,
    Session (..),
    sessionSchema,
    Profile (..),
    profileSchema,
    InvestorProfile (..),
    investorProfileSchema,
    Store (..),
    storeSchema,
    Product (..),
    productSchema,
    ShoppingList (..),
    shoppingListSchema,
    ShoppingListItem (..),
    shoppingListItemSchema,
    NudgeGoal (..),
    nudgeGoalSchema,
    NudgeLog (..),
    nudgeLogSchema,
  )
where

import Data.Int (Int32)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (Day, UTCTime)
import Data.UUID (UUID)
import GHC.Generics (Generic)
import Rel8

-- | An asset or a debt (kind = 'asset' | 'liability'), owned by user_id.
data Asset f = Asset
  { assetId :: Column f UUID,
    userId :: Column f Text,
    kind :: Column f Text,
    name :: Column f Text,
    category :: Column f Text,
    currency :: Column f Text,
    notes :: Column f (Maybe Text),
    createdAt :: Column f UTCTime,
    updatedAt :: Column f UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

deriving stock instance (f ~ Result) => Show (Asset f)

assetSchema :: TableSchema (Asset Name)
assetSchema =
  TableSchema
    { name = "assets",
      columns =
        Asset
          { assetId = "id",
            userId = "user_id",
            kind = "kind",
            name = "name",
            category = "category",
            currency = "currency",
            notes = "notes",
            createdAt = "created_at",
            updatedAt = "updated_at"
          }
    }

-- | The value (or balance, for debts) of an asset on a date. One per asset per date.
data Valuation f = Valuation
  { valuationId :: Column f UUID,
    assetId :: Column f UUID,
    value :: Column f Scientific,
    valuedAt :: Column f Day,
    note :: Column f (Maybe Text),
    createdAt :: Column f UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

deriving stock instance (f ~ Result) => Show (Valuation f)

valuationSchema :: TableSchema (Valuation Name)
valuationSchema =
  TableSchema
    { name = "valuations",
      columns =
        Valuation
          { valuationId = "id",
            assetId = "asset_id",
            value = "value",
            valuedAt = "valued_at",
            note = "note",
            createdAt = "created_at"
          }
    }

data Expense f = Expense
  { expenseId :: Column f UUID,
    userId :: Column f Text,
    date :: Column f Day,
    spentTime :: Column f (Maybe Text),
    amount :: Column f Scientific,
    currency :: Column f Text,
    category :: Column f Text,
    description :: Column f (Maybe Text),
    createdAt :: Column f UTCTime,
    updatedAt :: Column f UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

deriving stock instance (f ~ Result) => Show (Expense f)

expenseSchema :: TableSchema (Expense Name)
expenseSchema =
  TableSchema
    { name = "expenses",
      columns =
        Expense
          { expenseId = "id",
            userId = "user_id",
            date = "date",
            spentTime = "spent_time",
            amount = "amount",
            currency = "currency",
            category = "category",
            description = "description",
            createdAt = "created_at",
            updatedAt = "updated_at"
          }
    }

-- | One row per user who saved preferences (others get the defaults).
data Preference f = Preference
  { userId :: Column f Text,
    baseCurrency :: Column f Text,
    updatedAt :: Column f UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

deriving stock instance (f ~ Result) => Show (Preference f)

preferenceSchema :: TableSchema (Preference Name)
preferenceSchema =
  TableSchema
    { name = "preferences",
      columns =
        Preference
          { userId = "user_id",
            baseCurrency = "base_currency",
            updatedAt = "updated_at"
          }
    }

-- | A person who can sign in. @username@ is unique case-insensitively.
data User f = User
  { userId :: Column f Text,
    username :: Column f Text,
    passwordHash :: Column f Text,
    status :: Column f Text,
    createdAt :: Column f UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

userSchema :: TableSchema (User Name)
userSchema =
  TableSchema
    { name = "users",
      columns =
        User
          { userId = "id",
            username = "username",
            passwordHash = "password_hash",
            status = "status",
            createdAt = "created_at"
          }
    }

-- | A signed-in browser. Only the SHA-256 of the cookie token is stored.
data Session f = Session
  { tokenHash :: Column f Text,
    userId :: Column f Text,
    createdAt :: Column f UTCTime,
    expiresAt :: Column f UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

sessionSchema :: TableSchema (Session Name)
sessionSchema =
  TableSchema
    { name = "sessions",
      columns =
        Session
          { tokenHash = "token_hash",
            userId = "user_id",
            createdAt = "created_at",
            expiresAt = "expires_at"
          }
    }

-- | At most one per user; empty text = not set.
data Profile f = Profile
  { userId :: Column f Text,
    firstName :: Column f Text,
    lastName :: Column f Text,
    email :: Column f Text,
    cellPhone :: Column f Text,
    phone :: Column f Text,
    gender :: Column f Text,
    address :: Column f Text,
    city :: Column f Text
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

deriving stock instance (f ~ Result) => Show (Profile f)

profileSchema :: TableSchema (Profile Name)
profileSchema =
  TableSchema
    { name = "profiles",
      columns =
        Profile
          { userId = "user_id",
            firstName = "first_name",
            lastName = "last_name",
            email = "email",
            cellPhone = "cell_phone",
            phone = "phone",
            gender = "gender",
            address = "address",
            city = "city"
          }
    }

-- | The user's latest risk assessment: answers + computed result (see db/schema.sql).
data InvestorProfile f = InvestorProfile
  { userId :: Column f Text,
    timeHorizonYears :: Column f Int32,
    emergencyFundMonths :: Column f Int32,
    investableAmount :: Column f Scientific,
    monthlyContribution :: Column f Scientific,
    currency :: Column f Text,
    experienceLevel :: Column f Text,
    maxAcceptableLossPct :: Column f Int32,
    marketDropReaction :: Column f Text,
    esgPreference :: Column f Bool,
    capacityScore :: Column f Int32,
    toleranceScore :: Column f Int32,
    riskScore :: Column f Int32,
    riskTier :: Column f Text,
    equitiesPct :: Column f Int32,
    fixedIncomePct :: Column f Int32,
    alternativesPct :: Column f Int32,
    cashPct :: Column f Int32,
    createdAt :: Column f UTCTime,
    updatedAt :: Column f UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

investorProfileSchema :: TableSchema (InvestorProfile Name)
investorProfileSchema =
  TableSchema
    { name = "investor_profiles",
      columns =
        InvestorProfile
          { userId = "user_id",
            timeHorizonYears = "time_horizon_years",
            emergencyFundMonths = "emergency_fund_months",
            investableAmount = "investable_amount",
            monthlyContribution = "monthly_contribution",
            currency = "currency",
            experienceLevel = "experience_level",
            maxAcceptableLossPct = "max_acceptable_loss_pct",
            marketDropReaction = "market_drop_reaction",
            esgPreference = "esg_preference",
            capacityScore = "capacity_score",
            toleranceScore = "tolerance_score",
            riskScore = "risk_score",
            riskTier = "risk_tier",
            equitiesPct = "equities_pct",
            fixedIncomePct = "fixed_income_pct",
            alternativesPct = "alternatives_pct",
            cashPct = "cash_pct",
            createdAt = "created_at",
            updatedAt = "updated_at"
          }
    }

-- | A store where the user shops (optional coordinates from Apple MapKit).
data Store f = Store
  { storeId :: Column f UUID,
    userId :: Column f Text,
    name :: Column f Text,
    address :: Column f (Maybe Text),
    latitude :: Column f (Maybe Double),
    longitude :: Column f (Maybe Double),
    createdAt :: Column f UTCTime,
    updatedAt :: Column f UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

deriving stock instance (f ~ Result) => Show (Store f)

storeSchema :: TableSchema (Store Name)
storeSchema =
  TableSchema
    { name = "stores",
      columns =
        Store
          { storeId = "id",
            userId = "user_id",
            name = "name",
            address = "address",
            latitude = "latitude",
            longitude = "longitude",
            createdAt = "created_at",
            updatedAt = "updated_at"
          }
    }

-- | A reusable product in the user's catalog (brand/mark/provider + presentation).
data Product f = Product
  { productId :: Column f UUID,
    userId :: Column f Text,
    name :: Column f Text,
    brand :: Column f (Maybe Text),
    presentation :: Column f (Maybe Text),
    defaultUnit :: Column f Text,
    createdAt :: Column f UTCTime,
    updatedAt :: Column f UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

deriving stock instance (f ~ Result) => Show (Product f)

productSchema :: TableSchema (Product Name)
productSchema =
  TableSchema
    { name = "products",
      columns =
        Product
          { productId = "id",
            userId = "user_id",
            name = "name",
            brand = "brand",
            presentation = "presentation",
            defaultUnit = "default_unit",
            createdAt = "created_at",
            updatedAt = "updated_at"
          }
    }

-- | A shopping list for a specific store; completing it links an Expense.
data ShoppingList f = ShoppingList
  { shoppingListId :: Column f UUID,
    userId :: Column f Text,
    storeId :: Column f UUID,
    title :: Column f (Maybe Text),
    shoppingDate :: Column f Day,
    currency :: Column f Text,
    category :: Column f Text,
    status :: Column f Text,
    expenseId :: Column f (Maybe UUID),
    notes :: Column f (Maybe Text),
    createdAt :: Column f UTCTime,
    updatedAt :: Column f UTCTime,
    completedAt :: Column f (Maybe UTCTime)
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

deriving stock instance (f ~ Result) => Show (ShoppingList f)

shoppingListSchema :: TableSchema (ShoppingList Name)
shoppingListSchema =
  TableSchema
    { name = "shopping_lists",
      columns =
        ShoppingList
          { shoppingListId = "id",
            userId = "user_id",
            storeId = "store_id",
            title = "title",
            shoppingDate = "shopping_date",
            currency = "currency",
            category = "category",
            status = "status",
            expenseId = "expense_id",
            notes = "notes",
            createdAt = "created_at",
            updatedAt = "updated_at",
            completedAt = "completed_at"
          }
    }

-- | A product line item inside a shopping list.
data ShoppingListItem f = ShoppingListItem
  { itemId :: Column f UUID,
    shoppingListId :: Column f UUID,
    productId :: Column f UUID,
    unit :: Column f Text,
    quantity :: Column f Scientific,
    unitPrice :: Column f (Maybe Scientific),
    totalPrice :: Column f (Maybe Scientific),
    purchased :: Column f Bool,
    notes :: Column f (Maybe Text),
    position :: Column f Int32,
    createdAt :: Column f UTCTime,
    updatedAt :: Column f UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

deriving stock instance (f ~ Result) => Show (ShoppingListItem f)

shoppingListItemSchema :: TableSchema (ShoppingListItem Name)
shoppingListItemSchema =
  TableSchema
    { name = "shopping_list_items",
      columns =
        ShoppingListItem
          { itemId = "id",
            shoppingListId = "shopping_list_id",
            productId = "product_id",
            unit = "unit",
            quantity = "quantity",
            unitPrice = "unit_price",
            totalPrice = "total_price",
            purchased = "purchased",
            notes = "notes",
            position = "position",
            createdAt = "created_at",
            updatedAt = "updated_at"
          }
    }

-- | Per-user North Star savings goal, rescued cash total, and behavioral nudge settings.
data NudgeGoal f = NudgeGoal
  { userId :: Column f Text,
    goalName :: Column f Text,
    targetAmount :: Column f Scientific,
    currentAmount :: Column f Scientific,
    rescuedCashTotal :: Column f Scientific,
    currency :: Column f Text,
    targetCategories :: Column f Text,
    notificationsEnabled :: Column f Bool,
    createdAt :: Column f UTCTime,
    updatedAt :: Column f UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

deriving stock instance (f ~ Result) => Show (NudgeGoal f)

nudgeGoalSchema :: TableSchema (NudgeGoal Name)
nudgeGoalSchema =
  TableSchema
    { name = "nudge_goals",
      columns =
        NudgeGoal
          { userId = "user_id",
            goalName = "goal_name",
            targetAmount = "target_amount",
            currentAmount = "current_amount",
            rescuedCashTotal = "rescued_cash_total",
            currency = "currency",
            targetCategories = "target_categories",
            notificationsEnabled = "notifications_enabled",
            createdAt = "created_at",
            updatedAt = "updated_at"
          }
    }

-- | A generated predictive behavioral nudge and its resolution outcome.
data NudgeLog f = NudgeLog
  { nudgeId :: Column f UUID,
    userId :: Column f Text,
    criticalDay :: Column f Text,
    criticalCategory :: Column f Text,
    criticalHour :: Column f Int32,
    triggerDay :: Column f Text,
    triggerHour :: Column f Int32,
    triggerMinute :: Column f Int32,
    vulnerabilityScore :: Column f Scientific,
    nudgeMessage :: Column f Text,
    estimatedSaved :: Column f Scientific,
    currency :: Column f Text,
    outcome :: Column f Text,
    actualSaved :: Column f (Maybe Scientific),
    createdAt :: Column f UTCTime,
    resolvedAt :: Column f (Maybe UTCTime)
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

deriving stock instance (f ~ Result) => Show (NudgeLog f)

nudgeLogSchema :: TableSchema (NudgeLog Name)
nudgeLogSchema =
  TableSchema
    { name = "nudges_log",
      columns =
        NudgeLog
          { nudgeId = "id",
            userId = "user_id",
            criticalDay = "critical_day",
            criticalCategory = "critical_category",
            criticalHour = "critical_hour",
            triggerDay = "trigger_day",
            triggerHour = "trigger_hour",
            triggerMinute = "trigger_minute",
            vulnerabilityScore = "vulnerability_score",
            nudgeMessage = "nudge_message",
            estimatedSaved = "estimated_saved",
            currency = "currency",
            outcome = "outcome",
            actualSaved = "actual_saved",
            createdAt = "created_at",
            resolvedAt = "resolved_at"
          }
    }
