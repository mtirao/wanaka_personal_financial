-- | Queries and atomic resolution transactions for nudge goals and nudge logs.
-- Every query is scoped to the signed-in owner (user_id).
module NudgeRepo
  ( findNudgeGoal,
    upsertNudgeGoal,
    listNudges,
    findNudge,
    insertNudge,
    ResolveResult (..),
    resolveNudgeTx,
  )
where

import Data.Functor.Contravariant ((>$<))
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.UUID (UUID)
import Hasql.Pool (Pool, UsageError, use)
import Hasql.Session (statement)
import qualified Hasql.Transaction as Tx
import qualified Hasql.Transaction.Sessions as TxS
import Rel8
import Prelude hiding (filter, null)

import Tables

data ResolveResult
  = ResolveNotFound
  | ResolveAlreadyResolved
  | ResolveUpdated (NudgeLog Result)
  deriving stock (Show)

findNudgeGoal :: Text -> Pool -> IO (Either UsageError [NudgeGoal Result])
findNudgeGoal owner pool =
  use pool . statement () . run . select $ do
    g <- each nudgeGoalSchema
    where_ (g.userId ==. lit owner)
    pure g

upsertNudgeGoal :: NudgeGoal Result -> Pool -> IO (Either UsageError [NudgeGoal Result])
upsertNudgeGoal row pool =
  use pool . statement () . run $
    insert
      Insert
        { into = nudgeGoalSchema,
          rows = values [lit row],
          onConflict =
            DoUpdate
              Upsert
                { conflict = OnConstraint "nudge_goals_pkey",
                  set = \new _old -> new,
                  updateWhere = \_new _old -> lit True
                },
          returning = Returning id
        }

listNudges :: Text -> Maybe Int -> Pool -> IO (Either UsageError [NudgeLog Result])
listNudges owner mLimit pool =
  use pool . statement () . run . select . applyLimit . orderBy ((.createdAt) >$< desc) $ do
    n <- each nudgeLogSchema
    where_ (n.userId ==. lit owner)
    pure n
  where
    applyLimit = maybe id (limit . fromIntegral . Prelude.max 1) mLimit

findNudge :: Text -> UUID -> Pool -> IO (Either UsageError [NudgeLog Result])
findNudge owner nid pool =
  use pool . statement () . run . select $ do
    n <- each nudgeLogSchema
    where_ (n.userId ==. lit owner &&. n.nudgeId ==. lit nid)
    pure n

insertNudge :: NudgeLog Result -> Pool -> IO (Either UsageError [NudgeLog Result])
insertNudge row pool =
  use pool . statement () . run $
    insert
      Insert
        { into = nudgeLogSchema,
          rows = values [lit row],
          onConflict = Abort,
          returning = Returning id
        }

-- | Atomically resolve a pending nudge and (when avoided) credit the saved
-- amount toward the user's North Star goal & rescued_cash_total.
resolveNudgeTx ::
  Text ->
  UUID ->
  Text ->
  Maybe Scientific ->
  -- | Credit amount in the goal's currency (Nothing when not avoided or no goal conversion)
  Maybe Scientific ->
  UTCTime ->
  Pool ->
  IO (Either UsageError ResolveResult)
resolveNudgeTx owner nid newOutcome mActualSaved mGoalCredit now pool =
  use pool . TxS.transaction TxS.ReadCommitted TxS.Write $ do
    found <-
      Tx.statement () . run . select $ do
        n <- each nudgeLogSchema
        where_ (n.userId ==. lit owner &&. n.nudgeId ==. lit nid)
        pure n
    case found of
      [] -> pure ResolveNotFound
      (existing : _)
        | existing.outcome /= "pending" -> pure ResolveAlreadyResolved
        | otherwise -> do
            updated <-
              Tx.statement () . run $
                update
                  Update
                    { target = nudgeLogSchema,
                      from = pure (),
                      set = \_ row ->
                        NudgeLog
                          { nudgeId = row.nudgeId,
                            userId = row.userId,
                            criticalDay = row.criticalDay,
                            criticalCategory = row.criticalCategory,
                            criticalHour = row.criticalHour,
                            triggerDay = row.triggerDay,
                            triggerHour = row.triggerHour,
                            triggerMinute = row.triggerMinute,
                            vulnerabilityScore = row.vulnerabilityScore,
                            nudgeMessage = row.nudgeMessage,
                            estimatedSaved = row.estimatedSaved,
                            currency = row.currency,
                            outcome = lit newOutcome,
                            actualSaved = lit mActualSaved,
                            createdAt = row.createdAt,
                            resolvedAt = lit (Just now)
                          },
                      updateWhere = \_ row ->
                        row.userId ==. lit owner
                          &&. row.nudgeId ==. lit nid
                          &&. row.outcome ==. lit "pending",
                      returning = Returning id
                    }
            case updated of
              [] -> pure ResolveAlreadyResolved
              (row : _) -> do
                case (newOutcome, mGoalCredit) of
                  ("avoided", Just credit) | credit > 0 ->
                    Tx.statement () . run_ $
                      update
                          Update
                            { target = nudgeGoalSchema,
                              from = pure (),
                              set = \_ g ->
                                NudgeGoal
                                  { userId = g.userId,
                                    goalName = g.goalName,
                                    targetAmount = g.targetAmount,
                                    currentAmount = g.currentAmount + lit credit,
                                    rescuedCashTotal = g.rescuedCashTotal + lit credit,
                                    currency = g.currency,
                                    targetCategories = g.targetCategories,
                                    notificationsEnabled = g.notificationsEnabled,
                                    createdAt = g.createdAt,
                                    updatedAt = lit now
                                  },
                              updateWhere = \_ g -> g.userId ==. lit owner,
                              returning = NoReturning
                            }
                  _ -> pure ()
                pure (ResolveUpdated row)
