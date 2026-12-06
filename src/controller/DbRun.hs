-- | Running repository calls inside handlers.
module DbRun (runDb, runDbUnique) where

import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import Hasql.Pool (UsageError)
import Servant (Handler, err409)

import ApiError (throwApiError)
import DbError (DbFailure (..), classifyDbError, dbFailure)

-- | Run a query; DB errors become the standard responses ('dbFailure').
runDb :: Text -> IO (Either UsageError a) -> Handler a
runDb entity io = liftIO io >>= either (dbFailure entity) pure

-- | Like 'runDb', but a unique-constraint violation becomes 409 with this code and message.
runDbUnique :: Text -> Text -> Text -> IO (Either UsageError a) -> Handler a
runDbUnique entity code message io =
  liftIO io >>= \case
    Left e | classifyDbError e == UniqueViolation -> throwApiError err409 code message
    Left e -> dbFailure entity e
    Right a -> pure a
