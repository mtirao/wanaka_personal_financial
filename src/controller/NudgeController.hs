-- | Handlers for behavioral spending nudges and North Star savings goals.
module NudgeController
  ( getDashboardHandler,
    upsertGoalHandler,
    analyzeNudgesHandler,
    listHistoryHandler,
    resolveNudgeHandler,
    -- * Pure helpers (exported for unit tests)
    goalChecks,
    resolveChecks,
    toGoalDTO,
    toLogDTO,
    computeStats,
    encodeCategories,
    decodeCategories,
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator)
import Data.Scientific (Scientific, fromFloatDigits)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime (..), addDays, getCurrentTime)
import Data.UUID (UUID)
import Data.UUID.V4 (nextRandom)
import Hasql.Pool (Pool)
import Rel8 (Result)
import Servant

import ApiError (throwApiError)
import DbRun (runDb)
import ExpenseDTO (expenseCategories)
import ExpenseRepo (listExpenses)
import qualified Fx
import NudgeAnalysis
  ( AnalysisFailure (..),
    AnalysisOutput (..),
    analyzeSpending,
    defaultImpulsiveCategories,
    minExpensesForAnalysis,
    roundMoney,
  )
import NudgeDTO
import NudgeRepo
import PreferenceRepo (findPreferences)
import Tables
import Validation

encodeCategories :: [Text] -> Text
encodeCategories cats =
  let cleaned = nub (filter (`elem` expenseCategories) cats)
   in T.intercalate "," (if null cleaned then defaultImpulsiveCategories else cleaned)

decodeCategories :: Text -> [Text]
decodeCategories raw =
  let parts = filter (not . T.null) (map T.strip (T.splitOn "," raw))
   in if null parts then defaultImpulsiveCategories else parts

toGoalDTO :: NudgeGoal Result -> NudgeGoalDTO
toGoalDTO g =
  NudgeGoalDTO
    { goalName = g.goalName,
      targetAmount = g.targetAmount,
      currentAmount = g.currentAmount,
      rescuedCashTotal = g.rescuedCashTotal,
      currency = g.currency,
      targetCategories = decodeCategories g.targetCategories,
      notificationsEnabled = g.notificationsEnabled,
      progressPct = progressPercent g.currentAmount g.targetAmount,
      createdAt = g.createdAt,
      updatedAt = g.updatedAt
    }

progressPercent :: Scientific -> Scientific -> Int
progressPercent cur tgt
  | tgt <= 0 = 0
  | otherwise =
      let pct = round ((realToFrac cur / realToFrac tgt) * (100 :: Double)) :: Int
       in max 0 (min 100 pct)

toLogDTO :: NudgeLog Result -> NudgeLogDTO
toLogDTO n =
  NudgeLogDTO
    { key = n.nudgeId,
      criticalDay = n.criticalDay,
      criticalCategory = n.criticalCategory,
      criticalHour = fromIntegral n.criticalHour,
      triggerTime =
        NudgeTriggerTime
          { day = n.triggerDay,
            hour = fromIntegral n.triggerHour,
            minute = fromIntegral n.triggerMinute
          },
      vulnerabilityScore = realToFrac n.vulnerabilityScore,
      nudgeMessage = n.nudgeMessage,
      estimatedSaved = n.estimatedSaved,
      currency = n.currency,
      outcome = n.outcome,
      actualSaved = n.actualSaved,
      createdAt = n.createdAt,
      resolvedAt = n.resolvedAt
    }

computeStats :: Maybe (NudgeGoal Result) -> Text -> [NudgeLog Result] -> NudgeStatsDTO
computeStats mGoal fallbackCurrency logs =
  NudgeStatsDTO
    { totalNudges = length logs,
      pendingCount = pending,
      avoidedCount = avoided,
      spentCount = spent,
      dismissedCount = dismissed,
      avoidanceRatePct =
        let decided = avoided + spent
         in if decided == 0 then 0 else round ((fromIntegral avoided / fromIntegral decided) * (100 :: Double)),
      rescuedCashTotal = rescued,
      currency = maybe fallbackCurrency (.currency) mGoal
    }
  where
    pending = length [() | n <- logs, n.outcome == "pending"]
    avoided = length [() | n <- logs, n.outcome == "avoided"]
    spent = length [() | n <- logs, n.outcome == "spent"]
    dismissed = length [() | n <- logs, n.outcome == "dismissed"]
    rescued = case mGoal of
      Just g -> g.rescuedCashTotal
      Nothing ->
        sum [fromMaybe n.estimatedSaved n.actualSaved | n <- logs, n.outcome == "avoided"]

goalChecks :: UpsertNudgeGoalRequest -> [Check]
goalChecks req =
  [ requireText "goalName" 80 req.goalName,
    check (req.targetAmount > 0 && req.targetAmount <= 1e12) "targetAmount" "Must be more than 0 and at most 1,000,000,000,000",
    check (denominator (toRational req.targetAmount * 100) == 1) "targetAmount" "Use at most 2 decimal places",
    case req.currentAmount of
      Nothing -> Nothing
      Just c ->
        if c < 0 || c > 1e12
          then Just ("currentAmount", "Must be between 0 and 1,000,000,000,000")
          else
            if denominator (toRational c * 100) /= 1
              then Just ("currentAmount", "Use at most 2 decimal places")
              else Nothing,
    currencyCode req.currency,
    case req.targetCategories of
      Nothing -> Nothing
      Just [] -> Just ("targetCategories", "Select at least one category to monitor")
      Just cats ->
        let bad = filter (`notElem` expenseCategories) cats
         in check (null bad) "targetCategories" ("Unknown category: " <> T.intercalate ", " bad)
  ]

resolveChecks :: ResolveNudgeRequest -> [Check]
resolveChecks req =
  [ oneOf "outcome" resolveOutcomes req.outcome,
    case req.actualSaved of
      Nothing -> Nothing
      Just a ->
        if a < 0 || a > 1e12
          then Just ("actualSaved", "Must be between 0 and 1,000,000,000,000")
          else
            if denominator (toRational a * 100) /= 1
              then Just ("actualSaved", "Use at most 2 decimal places")
              else Nothing
  ]

resolveBaseCurrency :: Pool -> Text -> Handler Text
resolveBaseCurrency pool owner =
  runDb "PREFERENCES" (findPreferences owner pool) >>= \case
    (p : _) -> pure p.baseCurrency
    [] -> pure "USD"

-- | GET /api/nudges
getDashboardHandler :: Pool -> Text -> Handler NudgeDashboardDTO
getDashboardHandler pool owner = do
  mGoal <- listToMaybe <$> runDb "NUDGE_GOAL" (findNudgeGoal owner pool)
  baseCurr <- resolveBaseCurrency pool owner
  logs <- runDb "NUDGE" (listNudges owner (Just 50) pool)
  pure
    NudgeDashboardDTO
      { goal = fmap toGoalDTO mGoal,
        stats = computeStats mGoal baseCurr logs,
        recentNudges = map toLogDTO (take 20 logs)
      }
  where
    listToMaybe [] = Nothing
    listToMaybe (x : _) = Just x

-- | PUT /api/nudges/goal
upsertGoalHandler :: Pool -> Text -> UpsertNudgeGoalRequest -> Handler NudgeGoalDTO
upsertGoalHandler pool owner req = do
  runChecks (goalChecks req)
  existing <- runDb "NUDGE_GOAL" (findNudgeGoal owner pool)
  now <- liftIO getCurrentTime
  let mOld = case existing of
        (g : _) -> Just g
        [] -> Nothing
      cats = case req.targetCategories of
        Just cs -> encodeCategories cs
        Nothing -> maybe (encodeCategories defaultImpulsiveCategories) (.targetCategories) mOld
      notifEnabled = fromMaybe (maybe True (.notificationsEnabled) mOld) req.notificationsEnabled
      curAmount = fromMaybe (maybe 0 (.currentAmount) mOld) req.currentAmount
      row =
        NudgeGoal
          { userId = owner,
            goalName = T.strip req.goalName,
            targetAmount = req.targetAmount,
            currentAmount = curAmount,
            rescuedCashTotal = maybe 0 (.rescuedCashTotal) mOld,
            currency = req.currency,
            targetCategories = cats,
            notificationsEnabled = notifEnabled,
            createdAt = maybe now (.createdAt) mOld,
            updatedAt = now
          }
  saved <- runDb "NUDGE_GOAL" (upsertNudgeGoal row pool)
  pure . toGoalDTO $ case saved of
    (g : _) -> g
    [] -> row

-- | POST /api/nudges/analyze?tzOffsetMinutes=&lookbackDays=
analyzeNudgesHandler :: Pool -> Text -> Maybe Int -> Maybe Int -> Handler NudgePredictionDTO
analyzeNudgesHandler pool owner mTzOffset mLookback = do
  now <- liftIO getCurrentTime
  let todayDay = utctDay now
      lookbackDays = max 7 (min 365 (fromMaybe 90 mLookback))
      fromDay = addDays (negate (fromIntegral lookbackDays)) todayDay
      tzOffset = fromMaybe 0 mTzOffset
  mGoal <-
    runDb "NUDGE_GOAL" (findNudgeGoal owner pool) >>= \case
      (g : _) -> pure (Just g)
      [] -> pure Nothing
  baseCurr <- case mGoal of
    Just g -> pure g.currency
    Nothing -> resolveBaseCurrency pool owner
  let targetCats = maybe defaultImpulsiveCategories (decodeCategories . (.targetCategories)) mGoal
      fx = Fx.ratesFor baseCurr todayDay
  exps <- runDb "EXPENSE" (listExpenses owner (Just fromDay) (Just todayDay) pool)
  case analyzeSpending exps targetCats tzOffset fx (fmap (.goalName) mGoal) of
    Left (InsufficientExpenses count) ->
      throwApiError
        err422
        "INSUFFICIENT_EXPENSE_DATA"
        ( "Record at least "
            <> T.pack (show minExpensesForAnalysis)
            <> " expenses in the last "
            <> T.pack (show lookbackDays)
            <> " days to detect spending windows (currently "
            <> T.pack (show count)
            <> ")."
        )
    Left NoImpulsivePattern ->
      throwApiError
        err422
        "NO_IMPULSIVE_PATTERN"
        "No spending found in your monitored categories yet. Log a few expenses or adjust your monitored categories in Nudge settings."
    Right out -> do
      nid <- liftIO nextRandom
      let best = out.topCluster
          trig = out.triggerTime
          logRow =
            NudgeLog
              { nudgeId = nid,
                userId = owner,
                criticalDay = best.day,
                criticalCategory = best.category,
                criticalHour = fromIntegral best.hour,
                triggerDay = trig.day,
                triggerHour = fromIntegral trig.hour,
                triggerMinute = fromIntegral trig.minute,
                vulnerabilityScore = fromFloatDigits best.vulnerabilityScore,
                nudgeMessage = out.suggestedMessage,
                estimatedSaved = best.averageSpent,
                currency = baseCurr,
                outcome = "pending",
                actualSaved = Nothing,
                createdAt = now,
                resolvedAt = Nothing
              }
      _ <- runDb "NUDGE" (insertNudge logRow pool)
      pure
        NudgePredictionDTO
          { loggedNudgeId = nid,
            calculatedAt = now,
            currency = baseCurr,
            analyzedExpensesCount = out.analyzedCount,
            criticalDay = best.day,
            criticalCategory = best.category,
            averageCriticalHour = best.hour,
            vulnerabilityScore = best.vulnerabilityScore,
            estimatedSavings = best.averageSpent,
            triggerTime = trig,
            suggestedMessage = out.suggestedMessage,
            topClusters = out.topClusters,
            missingRates = out.missingRates
          }

-- | GET /api/nudges/history?limit=
listHistoryHandler :: Pool -> Text -> Maybe Int -> Handler [NudgeLogDTO]
listHistoryHandler pool owner mLimit = do
  let lim = min 100 (max 1 (fromMaybe 20 mLimit))
  logs <- runDb "NUDGE" (listNudges owner (Just lim) pool)
  pure (map toLogDTO logs)

-- | POST /api/nudges/{id}/resolve
resolveNudgeHandler :: Pool -> Text -> UUID -> ResolveNudgeRequest -> Handler NudgeLogDTO
resolveNudgeHandler pool owner nid req = do
  runChecks (resolveChecks req)
  existing <-
    runDb "NUDGE" (findNudge owner nid pool) >>= \case
      [] -> throwApiError err404 "NUDGE_NOT_FOUND" "No nudge with this id."
      (n : _) -> pure n
  now <- liftIO getCurrentTime
  mGoal <-
    runDb "NUDGE_GOAL" (findNudgeGoal owner pool) >>= \case
      (g : _) -> pure (Just g)
      [] -> pure Nothing
  let mActual =
        if req.outcome == "avoided"
          then Just (fromMaybe existing.estimatedSaved req.actualSaved)
          else Nothing
      mCredit = case (req.outcome, mActual, mGoal) of
        ("avoided", Just savedAmt, Just g) ->
          if g.currency == existing.currency
            then Just savedAmt
            else
              let fx = Fx.ratesFor g.currency (utctDay now)
               in fmap (\f -> roundMoney (realToFrac savedAmt * f)) (Fx.toBase fx existing.currency)
        _ -> Nothing
  runDb "NUDGE" (resolveNudgeTx owner nid req.outcome mActual mCredit now pool) >>= \case
    ResolveNotFound -> throwApiError err404 "NUDGE_NOT_FOUND" "No nudge with this id."
    ResolveAlreadyResolved -> throwApiError err409 "NUDGE_ALREADY_RESOLVED" "This nudge has already been resolved."
    ResolveUpdated row -> pure (toLogDTO row)
