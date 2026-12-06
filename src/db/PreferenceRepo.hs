-- | Per-user preferences (one row per user, keyed by user_id).
module PreferenceRepo (findPreferences, upsertPreferences) where

import Data.Text (Text)
import Hasql.Pool (Pool, UsageError, use)
import Hasql.Session (statement)
import Rel8
import Prelude hiding (filter, null)

import Tables

findPreferences :: Text -> Pool -> IO (Either UsageError [Preference Result])
findPreferences owner pool =
  use pool . statement () . run . select $ do
    p <- each preferenceSchema
    where_ (p.userId ==. lit owner)
    pure p

-- | Insert or replace the owner's row (INSERT ... ON CONFLICT (user_id) DO UPDATE).
upsertPreferences :: Preference Result -> Pool -> IO (Either UsageError [Preference Result])
upsertPreferences row pool =
  use pool . statement () . run $
    insert
      Insert
        { into = preferenceSchema,
          rows = values [lit row],
          onConflict =
            DoUpdate
              Upsert
                { -- the primary key, named in db/schema.sql
                  conflict = OnConstraint "preferences_pkey",
                  set = \new _old -> new,
                  updateWhere = \_new _old -> lit True
                },
          returning = Returning id
        }
