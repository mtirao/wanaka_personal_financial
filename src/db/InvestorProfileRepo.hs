-- | The user's investor profile (one row per user, replaced by each assessment).
module InvestorProfileRepo (findInvestorProfile, upsertInvestorProfile) where

import Data.Text (Text)
import Hasql.Pool (Pool, UsageError, use)
import Hasql.Session (statement)
import Rel8
import Prelude hiding (filter, null)

import Tables

findInvestorProfile :: Text -> Pool -> IO (Either UsageError [InvestorProfile Result])
findInvestorProfile owner pool =
  use pool . statement () . run . select $ do
    p <- each investorProfileSchema
    where_ (p.userId ==. lit owner)
    pure p

-- | Insert or replace the owner's row. The caller keeps created_at from the old row.
upsertInvestorProfile :: InvestorProfile Result -> Pool -> IO (Either UsageError [InvestorProfile Result])
upsertInvestorProfile row pool =
  use pool . statement () . run $
    insert
      Insert
        { into = investorProfileSchema,
          rows = values [lit row],
          onConflict =
            DoUpdate
              Upsert
                { conflict = OnConstraint "investor_profiles_pkey",
                  set = \new _old -> new,
                  updateWhere = \_new _old -> lit True
                },
          returning = Returning id
        }
