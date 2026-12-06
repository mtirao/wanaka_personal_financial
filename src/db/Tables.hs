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
