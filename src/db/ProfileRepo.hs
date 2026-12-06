-- | The signed-in user's profile (one row per user).
module ProfileRepo (findProfile, insertProfile, updateProfile) where

import Data.Text (Text)
import Hasql.Pool (Pool, UsageError, use)
import Hasql.Session (statement)
import Rel8
import Prelude hiding (filter, null)

import Tables

findProfile :: Text -> Pool -> IO (Either UsageError [Profile Result])
findProfile owner pool =
  use pool . statement () . run . select $ do
    p <- each profileSchema
    where_ (p.userId ==. lit owner)
    pure p

-- | A second profile for the same user violates the primary key (→ 409).
insertProfile :: Profile Result -> Pool -> IO (Either UsageError ())
insertProfile row pool =
  use pool . statement () . run_ $
    insert Insert {into = profileSchema, rows = values [lit row], onConflict = Abort, returning = NoReturning}

-- | Replaces every field; returns the owner id ([] when there is no profile).
updateProfile :: Profile Result -> Pool -> IO (Either UsageError [Text])
updateProfile row pool =
  use pool . statement () . run $
    update
      Update
        { target = profileSchema,
          from = pure (),
          set = \_ _ -> lit row,
          updateWhere = \_ p -> p.userId ==. lit row.userId,
          returning = Returning (.userId)
        }
