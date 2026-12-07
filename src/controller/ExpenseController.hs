-- | Handlers for expenses. @owner@ is the signed-in user's id.
module ExpenseController
  ( listExpensesHandler,
    createExpenseHandler,
    getExpenseHandler,
    updateExpenseHandler,
    patchExpenseHandler,
    deleteExpenseHandler,
    -- * Pure helpers (exported for unit tests)
    toExpenseDTO,
    fromRequest,
    expenseChecks,
  )
where

import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as Map
import Data.Char (isDigit)
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, UTCTime, getCurrentTime)
import Data.UUID (UUID)
import Data.UUID.V4 (nextRandom)
import Hasql.Pool (Pool)
import Rel8 (Result)
import Servant

import ApiError (throwApiError)
import DbRun (runDb)
import ExpenseDTO
import ExpenseRepo
import Tables
import Validation

expenseNotFound :: Handler a
expenseNotFound = throwApiError err404 "EXPENSE_NOT_FOUND" "No expense with this id."

toExpenseDTO :: Expense Result -> ExpenseDTO
toExpenseDTO = toExpenseDTOWithList Nothing

toExpenseDTOWithList :: Maybe UUID -> Expense Result -> ExpenseDTO
toExpenseDTOWithList mListId e =
  ExpenseDTO
    { key = e.expenseId,
      date = e.date,
      spentTime = e.spentTime,
      amount = e.amount,
      currency = e.currency,
      category = e.category,
      description = e.description,
      shoppingListId = mListId,
      createdAt = e.createdAt,
      updatedAt = e.updatedAt
    }

isValidSpentTime :: Text -> Bool
isValidSpentTime t = case T.unpack (T.strip t) of
  [h1, h2, ':', m1, m2]
    | all isDigit [h1, h2, m1, m2] ->
        let hh = read [h1, h2] :: Int
            mm = read [m1, m2] :: Int
         in hh >= 0 && hh <= 23 && mm >= 0 && mm <= 59
  _ -> False

spentTimeCheck :: Maybe Text -> Check
spentTimeCheck mt = case normalizeOptional mt of
  Nothing -> Nothing
  Just t -> check (isValidSpentTime t) "spentTime" "Use HH:MM in 24-hour format (00:00–23:59)"

expenseChecks :: Day -> ExpenseRequest -> [Check]
expenseChecks now req =
  [ check (req.amount > 0 && req.amount <= 1e12) "amount" "Must be more than 0 and at most 1,000,000,000,000",
    check (denominator (toRational req.amount * 100) == 1) "amount" "Use at most 2 decimal places",
    currencyCode req.currency,
    oneOf "category" expenseCategories req.category,
    notFuture now "date" req.date,
    spentTimeCheck req.spentTime,
    optionalText "description" 120 req.description
  ]

validate :: ExpenseRequest -> Handler ()
validate req = do
  now <- today
  runChecks (expenseChecks now req)

listExpensesHandler :: Pool -> Text -> Maybe Day -> Maybe Day -> Handler [ExpenseDTO]
listExpensesHandler pool owner from to = do
  exps <- runDb "EXPENSE" (listExpenses owner from to pool)
  links <- runDb "SHOPPING_LIST" (findExpenseShoppingListMap owner pool)
  pure [toExpenseDTOWithList (Map.lookup e.expenseId links) e | e <- exps]

createExpenseHandler :: Pool -> Text -> ExpenseRequest -> Handler ExpenseDTO
createExpenseHandler pool owner req = do
  validate req
  stamp <- liftIO getCurrentTime
  eid <- liftIO nextRandom
  let expense = fromRequest eid owner req stamp stamp
  runDb "EXPENSE" (insertExpense expense pool) >>= \case
    (e : _) -> pure (toExpenseDTO e)
    [] -> pure (toExpenseDTO expense)

getExpenseHandler :: Pool -> Text -> UUID -> Handler ExpenseDTO
getExpenseHandler pool owner eid =
  runDb "EXPENSE" (findExpense owner eid pool) >>= \case
    [] -> expenseNotFound
    (e : _) -> do
      links <- runDb "SHOPPING_LIST" (findExpenseShoppingListMap owner pool)
      pure (toExpenseDTOWithList (Map.lookup e.expenseId links) e)

updateExpenseHandler :: Pool -> Text -> UUID -> ExpenseRequest -> Handler ExpenseDTO
updateExpenseHandler pool owner eid req = do
  validate req
  stamp <- liftIO getCurrentTime
  -- createdAt is kept from the stored row (updateExpense ignores it here).
  runDb "EXPENSE" (updateExpense owner eid (fromRequest eid owner req stamp stamp) pool) >>= \case
    [] -> expenseNotFound
    (e : _) -> do
      links <- runDb "SHOPPING_LIST" (findExpenseShoppingListMap owner pool)
      pure (toExpenseDTOWithList (Map.lookup e.expenseId links) e)

-- | Partial update: missing fields keep their stored values, then the same rules as PUT apply.
patchExpenseHandler :: Pool -> Text -> UUID -> PatchExpenseRequest -> Handler ExpenseDTO
patchExpenseHandler pool owner eid patch = do
  existing <-
    runDb "EXPENSE" (findExpense owner eid pool) >>= \case
      [] -> expenseNotFound
      (e : _) -> pure e
  updateExpenseHandler pool owner eid
    ExpenseRequest
      { date = fromMaybe existing.date patch.date,
        spentTime = fromMaybe existing.spentTime patch.spentTime,
        amount = fromMaybe existing.amount patch.amount,
        currency = fromMaybe existing.currency patch.currency,
        category = fromMaybe existing.category patch.category,
        description = fromMaybe existing.description patch.description
      }

deleteExpenseHandler :: Pool -> Text -> UUID -> Handler NoContent
deleteExpenseHandler pool owner eid =
  runDb "EXPENSE" (deleteExpense owner eid pool) >>= \case
    [] -> expenseNotFound
    _ -> pure NoContent

fromRequest :: UUID -> Text -> ExpenseRequest -> UTCTime -> UTCTime -> Expense Result
fromRequest eid owner req created updated =
  Expense
    { expenseId = eid,
      userId = owner,
      date = req.date,
      spentTime = normalizeOptional req.spentTime,
      amount = req.amount,
      currency = req.currency,
      category = req.category,
      description = normalizeOptional req.description,
      createdAt = created,
      updatedAt = updated
    }
