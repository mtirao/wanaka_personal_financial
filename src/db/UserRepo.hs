-- | Users who can sign in.
module UserRepo (findUserByUsername, findUserById, insertUser, setPasswordHash) where

import Data.Text (Text)
import qualified Data.Text as T
import Hasql.Pool (Pool, UsageError, use)
import Hasql.Session (statement)
import Rel8
import Rel8.Expr.Text (lower)
import Prelude hiding (filter, null)

import Tables

-- | Case-insensitive match on the username (users_username_key is on lower(username)).
findUserByUsername :: Text -> Pool -> IO (Either UsageError [User Result])
findUserByUsername name pool =
  use pool . statement () . run . select $ do
    u <- each userSchema
    where_ (lower u.username ==. lit (T.toLower name))
    pure u

findUserById :: Text -> Pool -> IO (Either UsageError [User Result])
findUserById uid pool =
  use pool . statement () . run . select $ do
    u <- each userSchema
    where_ (u.userId ==. lit uid)
    pure u

insertUser :: User Result -> Pool -> IO (Either UsageError ())
insertUser row pool =
  use pool . statement () . run_ $
    insert Insert {into = userSchema, rows = values [lit row], onConflict = Abort, returning = NoReturning}

-- | Returns the ids of the updated users ([] when no such username).
setPasswordHash :: Text -> Text -> Pool -> IO (Either UsageError [Text])
setPasswordHash name hash pool =
  use pool . statement () . run $
    update
      Update
        { target = userSchema,
          from = pure (),
          set = \_ row ->
            User
              { userId = row.userId,
                username = row.username,
                passwordHash = lit hash,
                status = row.status,
                createdAt = row.createdAt
              },
          updateWhere = \_ row -> lower row.username ==. lit (T.toLower name),
          returning = Returning (.userId)
        }
