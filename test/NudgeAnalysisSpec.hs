module NudgeAnalysisSpec (spec) where

import Data.Maybe (catMaybes)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, DayOfWeek (..), UTCTime (..), fromGregorian, secondsToDiffTime)
import qualified Data.UUID as UUID
import Rel8 (Result)
import Test.Hspec

import qualified Fx
import NudgeAnalysis
import NudgeController (computeStats, decodeCategories, encodeCategories, goalChecks, resolveChecks)
import NudgeDTO
import Tables (Expense (..), NudgeGoal (..), NudgeLog (..))

mkExp :: Int -> Day -> Maybe Text -> Scientific -> Text -> Text -> UTCTime -> Expense Result
mkExp n d mTime amt curr cat created =
  Expense
    { expenseId = UUID.fromWords 0 0 0 (fromIntegral n),
      userId = "u-1",
      date = d,
      spentTime = mTime,
      amount = amt,
      currency = curr,
      category = cat,
      description = Nothing,
      createdAt = created,
      updatedAt = created
    }

spec :: Spec
spec = describe "NudgeAnalysis and NudgeController pure logic" $ do
  let today = fromGregorian 2026 12 7 -- Monday
      fxUsd = Fx.ratesFor "USD" today
      fri1 = fromGregorian 2026 11 20 -- Friday
      fri2 = fromGregorian 2026 11 27 -- Friday
      fri3 = fromGregorian 2026 12 4 -- Friday
      mon1 = fromGregorian 2026 11 23 -- Monday
      tue1 = fromGregorian 2026 11 24 -- Tuesday
      utcAt :: Day -> Int -> UTCTime
      utcAt d h = UTCTime d (secondsToDiffTime (fromIntegral (h * 3600)))

  describe "triggerBefore" $ do
    it "schedules 30 minutes before normal hours on the same weekday" $ do
      triggerBefore Friday 20 `shouldBe` NudgeTriggerTime "Friday" 19 30
      triggerBefore Tuesday 1 `shouldBe` NudgeTriggerTime "Tuesday" 0 30

    it "rolls back the weekday cleanly when the peak hour is midnight (00:xx)" $ do
      triggerBefore Monday 0 `shouldBe` NudgeTriggerTime "Sunday" 23 30
      triggerBefore Sunday 0 `shouldBe` NudgeTriggerTime "Saturday" 23 30

  describe "parseSpentHour" $ do
    it "accepts valid HH:MM and rejects invalid times" $ do
      parseSpentHour "00:00" `shouldBe` Just 0
      parseSpentHour "20:45" `shouldBe` Just 20
      parseSpentHour "23:59" `shouldBe` Just 23
      parseSpentHour "24:00" `shouldBe` Nothing
      parseSpentHour "9:30" `shouldBe` Nothing
      parseSpentHour "abc" `shouldBe` Nothing

  describe "analyzeSpending" $ do
    it "fails with InsufficientExpenses when fewer than 5 expenses exist" $ do
      let exps = [mkExp i fri1 (Just "20:00") 30 "USD" "dining" (utcAt fri1 20) | i <- [1 .. 4]]
      analyzeSpending exps defaultImpulsiveCategories 0 fxUsd Nothing `shouldBe` Left (InsufficientExpenses 4)

    it "fails with NoImpulsivePattern when no expense matches monitored categories" $ do
      let exps = [mkExp i mon1 (Just "10:00") 40 "USD" "groceries" (utcAt mon1 10) | i <- [1 .. 5]]
      analyzeSpending exps defaultImpulsiveCategories 0 fxUsd Nothing `shouldBe` Left NoImpulsivePattern

    it "identifies recurring Friday evening dining over a single large Tuesday purchase (60/40 weighting)" $ do
      let exps =
            [ mkExp 1 fri1 (Just "20:15") 40 "USD" "dining" (utcAt fri1 20),
              mkExp 2 fri2 (Just "20:45") 50 "USD" "dining" (utcAt fri2 20),
              mkExp 3 fri3 (Just "20:10") 30 "USD" "dining" (utcAt fri3 20),
              mkExp 4 tue1 (Just "15:00") 150 "USD" "shopping" (utcAt tue1 15),
              mkExp 5 mon1 (Just "09:00") 200 "USD" "utilities" (utcAt mon1 9) -- ignored (essential)
            ]
      case analyzeSpending exps defaultImpulsiveCategories 0 fxUsd (Just "Trip to Japan") of
        Left err -> expectationFailure ("expected analysis output, got " ++ show err)
        Right out -> do
          out.analyzedCount `shouldBe` 5
          out.topCluster.day `shouldBe` "Friday"
          out.topCluster.category `shouldBe` "dining"
          out.topCluster.hour `shouldBe` 20
          out.topCluster.transactionCount `shouldBe` 3
          out.topCluster.totalSpent `shouldBe` 120
          out.topCluster.averageSpent `shouldBe` 40
          out.triggerTime `shouldBe` NudgeTriggerTime "Friday" 19 30
          out.suggestedMessage `shouldSatisfy` T.isInfixOf "Fridays around 20:00"
          out.suggestedMessage `shouldSatisfy` T.isInfixOf "Trip to Japan"
          length out.topClusters `shouldBe` 2

    it "falls back to createdAt shifted by tzOffsetMinutes when spentTime is absent and tracks missing FX rates" $ do
      -- 23:30 UTC on Sunday (2026-11-22) with +60m offset = Monday 00:30 local -> trigger Sunday 23:30
      let sun = fromGregorian 2026 11 22
          exps =
            [ mkExp 1 sun Nothing 20 "USD" "entertainment" (UTCTime sun (secondsToDiffTime (23 * 3600 + 1800))),
              mkExp 2 sun Nothing 20 "USD" "entertainment" (UTCTime sun (secondsToDiffTime (23 * 3600 + 2400))),
              mkExp 3 mon1 (Just "12:00") 50 "ZZZ" "shopping" (utcAt mon1 12), -- unknown currency
              mkExp 4 mon1 (Just "10:00") 30 "USD" "groceries" (utcAt mon1 10),
              mkExp 5 tue1 (Just "10:00") 30 "USD" "groceries" (utcAt tue1 10)
            ]
      case analyzeSpending exps defaultImpulsiveCategories 60 fxUsd Nothing of
        Left err -> expectationFailure ("expected analysis output, got " ++ show err)
        Right out -> do
          out.topCluster.day `shouldBe` "Monday"
          out.topCluster.hour `shouldBe` 0
          out.triggerTime `shouldBe` NudgeTriggerTime "Sunday" 23 30
          out.missingRates `shouldBe` ["ZZZ"]

  describe "NudgeController pure helpers" $ do
    it "validates UpsertNudgeGoalRequest and ResolveNudgeRequest" $ do
      let validGoal =
            UpsertNudgeGoalRequest
              { goalName = "Trip to Japan",
                targetAmount = 3000,
                currentAmount = Just 450,
                currency = "USD",
                targetCategories = Just ["dining", "shopping"],
                notificationsEnabled = Just True
              }
      catMaybes (goalChecks validGoal) `shouldBe` []
      let badGoal =
            UpsertNudgeGoalRequest
              { goalName = "   ",
                targetAmount = 0,
                currentAmount = Just (-5),
                currency = "us",
                targetCategories = Just ["bogus"],
                notificationsEnabled = Nothing
              }
      map fst (catMaybes (goalChecks badGoal))
        `shouldBe` ["goalName", "targetAmount", "currentAmount", "currency", "targetCategories"]

      catMaybes (resolveChecks (ResolveNudgeRequest "avoided" (Just 25.50))) `shouldBe` []
      map fst (catMaybes (resolveChecks (ResolveNudgeRequest "invalid" (Just (-1)))))
        `shouldBe` ["outcome", "actualSaved"]

    it "round-trips encoded target categories and computes avoidance stats" $ do
      decodeCategories (encodeCategories ["dining", "shopping", "dining"]) `shouldBe` ["dining", "shopping"]
      let t0 = utcAt today 12
          goal :: NudgeGoal Result
          goal = NudgeGoal "u-1" "Japan" 3000 500 120 "USD" "dining,shopping" True t0 t0
          mkLog :: Int -> Text -> NudgeLog Result
          mkLog i oc = NudgeLog (UUID.fromWords 0 0 0 (fromIntegral i)) "u-1" "Friday" "dining" 20 "Friday" 19 30 0.9 "msg" 40 "USD" oc Nothing t0 Nothing
          stats = computeStats (Just goal) "EUR" [mkLog 1 "avoided", mkLog 2 "avoided", mkLog 3 "spent", mkLog 4 "pending", mkLog 5 "dismissed"]
      stats.totalNudges `shouldBe` 5
      stats.avoidedCount `shouldBe` 2
      stats.spentCount `shouldBe` 1
      stats.pendingCount `shouldBe` 1
      stats.dismissedCount `shouldBe` 1
      stats.avoidanceRatePct `shouldBe` 67
      stats.rescuedCashTotal `shouldBe` 120
      stats.currency `shouldBe` "USD"
