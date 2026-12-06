-- | The signed-in user's investor profile (formerly wanaka_investor_profile's
-- /api/v1/profiles/{userId}). An assessment is scored here and replaces the
-- stored profile; there is no event outbox in the monolith.
module InvestorProfileController
  ( getInvestorProfileHandler,
    assessInvestorProfileHandler,
    requireCurrentInvestorProfile,
    -- * Pure helpers (exported for unit tests)
    assessmentChecks,
    toRow,
    toDTO,
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson (object, (.=))
import Data.Maybe (listToMaybe)
import Data.Ratio (denominator)
import Data.Text (Text)
import Data.Time (UTCTime, getCurrentTime)
import Hasql.Pool (Pool)
import Rel8 (Result)
import Servant

import ApiError (apiErrorWithDetails, throwApiError)
import DbRun (runDb)
import InvestorProfileDTO
import InvestorProfilePolicy (Standing (..), standing)
import qualified InvestorProfilePolicy as Policy
import InvestorProfileRepo
import InvestorScoring (Evaluation (..), evaluate)
import Tables (InvestorProfile (..))
import Validation

getInvestorProfileHandler :: Pool -> Text -> Handler InvestorProfileDTO
getInvestorProfileHandler pool owner = do
  now <- liftIO getCurrentTime
  runDb "INVESTOR_PROFILE" (findInvestorProfile owner pool) >>= \case
    (p : _) -> maybe corrupt pure (toDTO now p)
    [] -> throwApiError err404 "INVESTOR_PROFILE_NOT_FOUND" "No investor profile yet: take the assessment."

-- | Scores the answers and creates or replaces the profile.
assessInvestorProfileHandler :: Pool -> Text -> AssessmentRequest -> Handler InvestorProfileDTO
assessInvestorProfileHandler pool owner req = do
  validate req
  now <- liftIO getCurrentTime
  existing <- runDb "INVESTOR_PROFILE" (findInvestorProfile owner pool)
  let created = case existing of
        (p : _) -> p.createdAt
        [] -> now
      row = toRow owner req (evaluate req.capacity req.tolerance) created now
  runDb "INVESTOR_PROFILE" (upsertInvestorProfile row pool) >>= \case
    (p : _) -> maybe corrupt pure (toDTO now p)
    [] -> maybe corrupt pure (toDTO now row)

-- | Guard for handlers that record information: 403 INVESTOR_PROFILE_REQUIRED when
-- the user has never been assessed, 403 INVESTOR_PROFILE_EXPIRED (errorDetails
-- { reviewDueAt }) when the last assessment is a year old or more.
requireCurrentInvestorProfile :: Pool -> Text -> Handler ()
requireCurrentInvestorProfile pool owner = do
  now <- liftIO getCurrentTime
  rows <- runDb "INVESTOR_PROFILE" (findInvestorProfile owner pool)
  case standing now (listToMaybe [p.updatedAt | p <- rows]) of
    Current _ -> pure ()
    Missing ->
      throwApiError err403 "INVESTOR_PROFILE_REQUIRED" "Complete your investor profile before adding information."
    Expired due ->
      throwError $
        apiErrorWithDetails
          err403
          "INVESTOR_PROFILE_EXPIRED"
          "Your investor profile is more than a year old: review it before adding information."
          (Just (object ["reviewDueAt" .= due]))

-- | A stored enum value this build doesn't know (the table's CHECKs should prevent it).
corrupt :: Handler a
corrupt = throwApiError err500 "INTERNAL_ERROR" "The stored investor profile could not be read."

assessmentChecks :: AssessmentRequest -> [Check]
assessmentChecks req =
  [ check (between 1 60 c.timeHorizonYears) "capacity.timeHorizonYears" "Must be between 1 and 60 years",
    check (between 0 120 c.emergencyFundMonths) "capacity.emergencyFundMonths" "Must be between 0 and 120 months",
    check (c.investableAmount > 0) "capacity.investableAmount" "Must be more than 0",
    currencyCodeField "capacity.currency" c.currency,
    check (between 0 100 t.maxAcceptableLossPct) "tolerance.maxAcceptableLossPct" "Must be between 0 and 100"
  ]
    ++ money "capacity.investableAmount" c.investableAmount
    ++ money "capacity.monthlyContribution" c.monthlyContribution
  where
    c = req.capacity
    t = req.tolerance
    between lo hi x = x >= lo && x <= (hi :: Int)
    money field amount =
      [ check (amount >= 0 && amount <= 1e15) field "Must be between 0 and 1,000,000,000,000,000",
        check (denominator (toRational amount * 100) == 1) field "Use at most 2 decimal places"
      ]

validate :: AssessmentRequest -> Handler ()
validate = runChecks . assessmentChecks

toRow :: Text -> AssessmentRequest -> Evaluation -> UTCTime -> UTCTime -> InvestorProfile Result
toRow owner req ev created now =
  InvestorProfile
    { userId = owner,
      timeHorizonYears = fromIntegral c.timeHorizonYears,
      emergencyFundMonths = fromIntegral c.emergencyFundMonths,
      investableAmount = c.investableAmount,
      monthlyContribution = c.monthlyContribution,
      currency = c.currency,
      experienceLevel = toText t.experienceLevel,
      maxAcceptableLossPct = fromIntegral t.maxAcceptableLossPct,
      marketDropReaction = toText t.marketDropReaction,
      esgPreference = t.esgPreference,
      capacityScore = fromIntegral ev.capacityScore,
      toleranceScore = fromIntegral ev.toleranceScore,
      riskScore = fromIntegral ev.riskScore,
      riskTier = toText ev.riskTier,
      equitiesPct = fromIntegral a.equitiesPct,
      fixedIncomePct = fromIntegral a.fixedIncomePct,
      alternativesPct = fromIntegral a.alternativesPct,
      cashPct = fromIntegral a.cashPct,
      createdAt = created,
      updatedAt = now
    }
  where
    c = req.capacity
    t = req.tolerance
    a = ev.targetAllocation

toDTO :: UTCTime -> InvestorProfile Result -> Maybe InvestorProfileDTO
toDTO now p = do
  level <- fromText p.experienceLevel
  reaction <- fromText p.marketDropReaction
  tier <- fromText p.riskTier
  pure
    InvestorProfileDTO
      { capacity =
          FinancialCapacity
            { timeHorizonYears = fromIntegral p.timeHorizonYears,
              emergencyFundMonths = fromIntegral p.emergencyFundMonths,
              investableAmount = p.investableAmount,
              monthlyContribution = p.monthlyContribution,
              currency = p.currency
            },
        tolerance =
          RiskTolerance
            { experienceLevel = level,
              maxAcceptableLossPct = fromIntegral p.maxAcceptableLossPct,
              marketDropReaction = reaction,
              esgPreference = p.esgPreference
            },
        capacityScore = fromIntegral p.capacityScore,
        toleranceScore = fromIntegral p.toleranceScore,
        riskScore = fromIntegral p.riskScore,
        riskTier = tier,
        targetAllocation =
          AllocationTarget
            { equitiesPct = fromIntegral p.equitiesPct,
              fixedIncomePct = fromIntegral p.fixedIncomePct,
              alternativesPct = fromIntegral p.alternativesPct,
              cashPct = fromIntegral p.cashPct
            },
        createdAt = p.createdAt,
        updatedAt = p.updatedAt,
        reviewDueAt = Policy.reviewDueAt p.updatedAt,
        reviewRequired = case standing now (Just p.updatedAt) of
          Current _ -> False
          _ -> True
      }
