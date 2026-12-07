-- | Predictive behavioral spending analysis (ported from NudgeFin).
--
-- Isolates recurring temporal high-risk windows (day of week, discretionary
-- category, local hour) by weighting transaction frequency (60%) and spend
-- volume (40%) normalized in the target currency, then computes a preventive
-- nudge trigger 30 minutes prior.
module NudgeAnalysis
  ( defaultImpulsiveCategories,
    minExpensesForAnalysis,
    AnalysisFailure (..),
    AnalysisOutput (..),
    analyzeSpending,
    triggerBefore,
    dayOfWeekName,
    previousDayOfWeek,
    parseSpentHour,
    roundMoney,
  )
where

import Data.Char (isDigit)
import Data.List (sort, sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..), comparing)
import Data.Scientific (Scientific, fromFloatDigits)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (DayOfWeek (..), LocalTime (..), TimeOfDay (..), dayOfWeek, minutesToTimeZone, utcToLocalTime)
import Rel8 (Result)

import qualified Fx
import FxDTO (FxRates (..))
import NudgeDTO (NudgeTriggerTime (..), RiskClusterDTO (..))
import Tables (Expense (..))

-- | Default non-essential categories monitored for impulsive spending windows.
defaultImpulsiveCategories :: [Text]
defaultImpulsiveCategories = ["dining", "shopping", "entertainment"]

-- | Minimum historical expenses required before inferring recurring patterns.
minExpensesForAnalysis :: Int
minExpensesForAnalysis = 5

data AnalysisFailure
  = InsufficientExpenses Int
  | NoImpulsivePattern
  deriving stock (Eq, Show)

data AnalysisOutput = AnalysisOutput
  { analyzedCount :: Int,
    topCluster :: RiskClusterDTO,
    topClusters :: [RiskClusterDTO],
    triggerTime :: NudgeTriggerTime,
    suggestedMessage :: Text,
    missingRates :: [Text]
  }
  deriving stock (Eq, Show)

-- | Analyze expenses to find the highest-risk discretionary spending window.
analyzeSpending ::
  [Expense Result] ->
  -- | Discretionary categories to monitor (empty falls back to 'defaultImpulsiveCategories')
  [Text] ->
  -- | Client local timezone offset from UTC in minutes (e.g. +60 for CET, -300 for EST)
  Int ->
  -- | FX rates re-based to the output currency
  FxRates ->
  -- | Optional North Star savings goal name for the suggested nudge message
  Maybe Text ->
  Either AnalysisFailure AnalysisOutput
analyzeSpending expenses rawCats tzOffsetMinutes fx mGoalName
  | length expenses < minExpensesForAnalysis = Left (InsufficientExpenses (length expenses))
  | Map.null grouped = Left NoImpulsivePattern
  | otherwise =
      Right
        AnalysisOutput
          { analyzedCount = length expenses,
            topCluster = best,
            topClusters = take 5 ranked,
            triggerTime = trigger,
            suggestedMessage = buildMessage best fx.base mGoalName,
            missingRates = sort (Set.toList missingSet)
          }
  where
    targetSet =
      Set.fromList $
        if null rawCats then defaultImpulsiveCategories else rawCats

    -- Separate convertible discretionary expenses from currencies missing FX rates
    (grouped, missingSet) = foldl step (Map.empty, Set.empty) expenses

    step (acc, missing) e
      | not (Set.member e.category targetSet) = (acc, missing)
      | otherwise = case Fx.toBase fx e.currency of
          Nothing -> (acc, Set.insert e.currency missing)
          Just factor ->
            let converted = realToFrac e.amount * factor :: Double
                (dow, hr) = resolveLocalWindow tzOffsetMinutes e
                k = (dow, e.category, hr)
                acc' = Map.insertWith (\(c1, s1) (c2, s2) -> (c1 + c2, s1 + s2)) k (1 :: Int, converted) acc
             in (acc', missing)

    entries = Map.toList grouped
    maxCount = max 1 (maximum [cnt | (_, (cnt, _)) <- entries])
    maxSpent = max 1e-9 (maximum [amt | (_, (_, amt)) <- entries])

    clusters =
      [ let rawScore =
              (fromIntegral cnt / fromIntegral maxCount) * 0.6
                + (amt / maxSpent) * 0.4
            score = round2Double rawScore
            avgAmt = amt / fromIntegral cnt
         in ( (Down score, Down cnt, Down amt, dow, cat, hr),
              RiskClusterDTO
                { day = dayOfWeekName dow,
                  category = cat,
                  hour = hr,
                  transactionCount = cnt,
                  totalSpent = roundMoney amt,
                  averageSpent = roundMoney avgAmt,
                  vulnerabilityScore = score
                }
            )
        | ((dow, cat, hr), (cnt, amt)) <- entries
      ]

    sorted = sortBy (comparing fst) clusters
    ranked = map snd sorted
    best = case ranked of
      (x : _) -> x
      [] -> error "NudgeAnalysis: impossible empty ranked list"

    bestDow = case sorted of
      (((_, _, _, d, _, _), _) : _) -> d
      [] -> Monday

    trigger = triggerBefore bestDow best.hour

-- | Resolve the local (dayOfWeek, hour) of an expense.
-- Uses explicit @spentTime@ + @date@ when present; otherwise shifts @createdAt@
-- by @tzOffsetMinutes@.
resolveLocalWindow :: Int -> Expense Result -> (DayOfWeek, Int)
resolveLocalWindow tzOffsetMinutes e =
  case e.spentTime >>= parseSpentHour of
    Just hr -> (dayOfWeek e.date, hr)
    Nothing ->
      let tz = minutesToTimeZone (clampTz tzOffsetMinutes)
          LocalTime localDay localTod = utcToLocalTime tz e.createdAt
       in (dayOfWeek localDay, todHour localTod)
  where
    clampTz n = max (-720) (min 840 n)

-- | Parse the hour component (0..23) from an @"HH:MM"@ string.
parseSpentHour :: Text -> Maybe Int
parseSpentHour t = case T.unpack (T.strip t) of
  [h1, h2, ':', m1, m2]
    | all isDigit [h1, h2, m1, m2] ->
        let hh = read [h1, h2] :: Int
            mm = read [m1, m2] :: Int
         in if hh >= 0 && hh <= 23 && mm >= 0 && mm <= 59 then Just hh else Nothing
  _ -> Nothing

-- | Preventive alert time 30 minutes before the peak hour, rolling back the
-- weekday cleanly when the peak hour is midnight (00:xx -> previous day 23:30).
triggerBefore :: DayOfWeek -> Int -> NudgeTriggerTime
triggerBefore dow peakHour
  | peakHour <= 0 =
      NudgeTriggerTime
        { day = dayOfWeekName (previousDayOfWeek dow),
          hour = 23,
          minute = 30
        }
  | otherwise =
      NudgeTriggerTime
        { day = dayOfWeekName dow,
          hour = peakHour - 1,
          minute = 30
        }

dayOfWeekName :: DayOfWeek -> Text
dayOfWeekName = \case
  Monday -> "Monday"
  Tuesday -> "Tuesday"
  Wednesday -> "Wednesday"
  Thursday -> "Thursday"
  Friday -> "Friday"
  Saturday -> "Saturday"
  Sunday -> "Sunday"

previousDayOfWeek :: DayOfWeek -> DayOfWeek
previousDayOfWeek = \case
  Monday -> Sunday
  Tuesday -> Monday
  Wednesday -> Tuesday
  Thursday -> Wednesday
  Friday -> Thursday
  Saturday -> Friday
  Sunday -> Saturday

buildMessage :: RiskClusterDTO -> Text -> Maybe Text -> Text
buildMessage c curr mGoal =
  "Heads up! "
    <> c.day
    <> "s around "
    <> pad2 c.hour
    <> ":00 usually mean "
    <> categoryPhrase c.category
    <> " spending. Skip it today and rescue ~"
    <> formatEstimate curr c.averageSpent
    <> goalTail
  where
    goalTail = case fmap T.strip mGoal of
      Just g | not (T.null g) -> " toward " <> g <> "!"
      _ -> "!"

categoryPhrase :: Text -> Text
categoryPhrase = \case
  "dining" -> "dining out"
  "groceries" -> "supermarket"
  "fitness" -> "gym & sports"
  "housing" -> "rent & home"
  "utilities" -> "bills & utilities"
  other -> other

formatEstimate :: Text -> Scientific -> Text
formatEstimate curr amt =
  let cents = round (realToFrac amt * 100 :: Double) :: Integer
      whole = cents `div` 100
      remCents = abs (cents `mod` 100)
   in curr <> " " <> T.pack (show whole) <> "." <> pad2 (fromIntegral remCents)

pad2 :: Int -> Text
pad2 n
  | n < 10 = "0" <> T.pack (show n)
  | otherwise = T.pack (show n)

round2Double :: Double -> Double
round2Double x = fromIntegral (round (x * 100) :: Int) / 100

roundMoney :: Double -> Scientific
roundMoney x = fromFloatDigits (fromIntegral (round (x * 100) :: Integer) / (100.0 :: Double))
