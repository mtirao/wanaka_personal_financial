-- | Queries for expenses, always scoped to the owner (user_id).
module ExpenseRepo (listExpenses, findExpense, findExpenseShoppingListMap, insertExpense, updateExpense, deleteExpense) where

import Data.Functor.Contravariant ((>$<))
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time (Day)
import Data.UUID (UUID)
import Hasql.Pool (Pool, UsageError, use)
import Hasql.Session (statement)
import Rel8
import Prelude hiding (filter, null)

import Tables

-- | Optionally limited to [from, to] (inclusive); newest date first.
listExpenses :: Text -> Maybe Day -> Maybe Day -> Pool -> IO (Either UsageError [Expense Result])
listExpenses owner from to pool =
  use pool . statement () . run . select . orderBy (((.date) >$< desc) <> ((.createdAt) >$< desc)) $ do
    e <- each expenseSchema
    where_ (e.userId ==. lit owner)
    where_ (maybe (lit True) (\d -> e.date >=. lit d) from)
    where_ (maybe (lit True) (\d -> e.date <=. lit d) to)
    pure e

findExpense :: Text -> UUID -> Pool -> IO (Either UsageError [Expense Result])
findExpense owner eid pool =
  use pool . statement () . run . select $ do
    e <- each expenseSchema
    where_ (e.userId ==. lit owner &&. e.expenseId ==. lit eid)
    pure e

-- | Map from expenseId -> shoppingListId for expenses linked to a user's shopping lists.
findExpenseShoppingListMap :: Text -> Pool -> IO (Either UsageError (Map.Map UUID UUID))
findExpenseShoppingListMap owner pool =
  fmap (Map.fromList . mapMaybe (\(lid, mEid) -> fmap (\eid -> (eid, lid)) mEid))
    <$> ( use pool . statement () . run . select $ do
            l <- each shoppingListSchema
            where_ (l.userId ==. lit owner)
            pure (l.shoppingListId, l.expenseId)
        )

insertExpense :: Expense Result -> Pool -> IO (Either UsageError [Expense Result])
insertExpense expense pool =
  use pool . statement () . run $
    insert Insert {into = expenseSchema, rows = values [lit expense], onConflict = Abort, returning = Returning id}

-- | Replaces every editable field; returns [] when not found / not owned.
updateExpense :: Text -> UUID -> Expense Result -> Pool -> IO (Either UsageError [Expense Result])
updateExpense owner eid new pool =
  use pool . statement () . run $
    update
      Update
        { target = expenseSchema,
          from = pure (),
          set = \_ row ->
            Expense
              { expenseId = row.expenseId,
                userId = row.userId,
                date = lit new.date,
                spentTime = lit new.spentTime,
                amount = lit new.amount,
                currency = lit new.currency,
                category = lit new.category,
                description = lit new.description,
                createdAt = row.createdAt,
                updatedAt = lit new.updatedAt
              },
          updateWhere = \_ row -> row.userId ==. lit owner &&. row.expenseId ==. lit eid,
          returning = Returning id
        }

deleteExpense :: Text -> UUID -> Pool -> IO (Either UsageError [UUID])
deleteExpense owner eid pool =
  use pool . statement () . run $
    delete
      Delete
        { from = expenseSchema,
          using = pure (),
          deleteWhere = \_ row -> row.userId ==. lit owner &&. row.expenseId ==. lit eid,
          returning = Returning (.expenseId)
        }
