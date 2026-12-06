-- | Risk scoring, ported unchanged from wanaka_investor_profile (Domain.Scoring).
--
-- * capacity (objective): time horizon (4 pts/year, max 60) + emergency fund
--   (6 pts/month, max 40);
-- * tolerance (subjective): experience (10/25/40) + reaction to a market drop
--   (0/15/35/60);
-- * risk score = min capacity tolerance, so what the user can afford caps what
--   they would like; tiers cut at 20/40/60/80, each with a fixed target allocation.
--
-- Investable amount, monthly contribution, max acceptable loss and the ESG
-- preference are recorded but don't affect the score.
module InvestorScoring (Evaluation (..), evaluate, scoreCapacity, scoreTolerance, scoreToTier, tierToAllocation) where

import InvestorProfileDTO

data Evaluation = Evaluation
  { capacityScore :: Int,
    toleranceScore :: Int,
    riskScore :: Int,
    riskTier :: RiskTier,
    targetAllocation :: AllocationTarget
  }
  deriving stock (Show, Eq)

evaluate :: FinancialCapacity -> RiskTolerance -> Evaluation
evaluate cap tol =
  let c = scoreCapacity cap
      t = scoreTolerance tol
      score = min c t
      tier = scoreToTier score
   in Evaluation {capacityScore = c, toleranceScore = t, riskScore = score, riskTier = tier, targetAllocation = tierToAllocation tier}

scoreCapacity :: FinancialCapacity -> Int
scoreCapacity cap =
  let horizonPts = min 60 (cap.timeHorizonYears * 4) -- max at 15+ years
      bufferPts = min 40 (cap.emergencyFundMonths * 6) -- max at 7+ months
   in max 0 (min 100 (horizonPts + bufferPts))

scoreTolerance :: RiskTolerance -> Int
scoreTolerance tol =
  let expPts = case tol.experienceLevel of
        Beginner -> 10
        Intermediate -> 25
        Advanced -> 40
      reactionPts = case tol.marketDropReaction of
        SellEverything -> 0
        SellSome -> 15
        Hold -> 35
        BuyMore -> 60
   in min 100 (expPts + reactionPts)

scoreToTier :: Int -> RiskTier
scoreToTier s
  | s < 20 = Conservative
  | s < 40 = Moderate
  | s < 60 = Balanced
  | s < 80 = Growth
  | otherwise = Aggressive

-- | Each row sums to 100 (the table has a CHECK for it).
tierToAllocation :: RiskTier -> AllocationTarget
tierToAllocation = \case
  Conservative -> AllocationTarget 20 55 0 25
  Moderate -> AllocationTarget 40 45 5 10
  Balanced -> AllocationTarget 60 30 5 5
  Growth -> AllocationTarget 80 15 5 0
  Aggressive -> AllocationTarget 90 0 10 0
