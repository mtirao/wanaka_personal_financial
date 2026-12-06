module InvestorScoringSpec (spec) where

import Test.Hspec
import Test.QuickCheck

import InvestorProfileDTO
import InvestorScoring

mkCapacity :: Int -> Int -> FinancialCapacity
mkCapacity yrs mos =
  FinancialCapacity
    { timeHorizonYears = yrs,
      emergencyFundMonths = mos,
      investableAmount = 10000,
      monthlyContribution = 500,
      currency = "USD"
    }

mkTolerance :: ExperienceLevel -> MarketDropReaction -> RiskTolerance
mkTolerance lvl react =
  RiskTolerance
    { experienceLevel = lvl,
      maxAcceptableLossPct = 20,
      marketDropReaction = react,
      esgPreference = False
    }

spec :: Spec
spec = describe "InvestorScoring" $ do
  describe "scoreCapacity" $ do
    it "scores horizon at 4 pts/year (capped at 60) and emergency fund at 6 pts/month (capped at 40)" $ do
      scoreCapacity (mkCapacity 1 0) `shouldBe` 4
      scoreCapacity (mkCapacity 10 0) `shouldBe` 40
      scoreCapacity (mkCapacity 15 0) `shouldBe` 60
      scoreCapacity (mkCapacity 60 0) `shouldBe` 60
      scoreCapacity (mkCapacity 0 6) `shouldBe` 36
      scoreCapacity (mkCapacity 0 7) `shouldBe` 40
      scoreCapacity (mkCapacity 0 120) `shouldBe` 40
      scoreCapacity (mkCapacity 15 7) `shouldBe` 100
      scoreCapacity (mkCapacity 60 120) `shouldBe` 100

    it "floors negative inputs at 0" $ do
      scoreCapacity (mkCapacity (-10) (-5)) `shouldBe` 0

    it "ignores investableAmount, monthlyContribution, and currency" $ do
      let c1 = FinancialCapacity 10 5 100 0 "USD"
          c2 = FinancialCapacity 10 5 1000000 50000 "EUR"
      scoreCapacity c1 `shouldBe` scoreCapacity c2

  describe "scoreTolerance" $ do
    it "computes exact scores for all 12 experience x reaction combinations" $ do
      scoreTolerance (mkTolerance Beginner SellEverything) `shouldBe` 10
      scoreTolerance (mkTolerance Beginner SellSome) `shouldBe` 25
      scoreTolerance (mkTolerance Beginner Hold) `shouldBe` 45
      scoreTolerance (mkTolerance Beginner BuyMore) `shouldBe` 70
      scoreTolerance (mkTolerance Intermediate SellEverything) `shouldBe` 25
      scoreTolerance (mkTolerance Intermediate SellSome) `shouldBe` 40
      scoreTolerance (mkTolerance Intermediate Hold) `shouldBe` 60
      scoreTolerance (mkTolerance Intermediate BuyMore) `shouldBe` 85
      scoreTolerance (mkTolerance Advanced SellEverything) `shouldBe` 40
      scoreTolerance (mkTolerance Advanced SellSome) `shouldBe` 55
      scoreTolerance (mkTolerance Advanced Hold) `shouldBe` 75
      scoreTolerance (mkTolerance Advanced BuyMore) `shouldBe` 100

    it "ignores maxAcceptableLossPct and esgPreference" $ do
      let t1 = RiskTolerance Intermediate 5 Hold False
          t2 = RiskTolerance Intermediate 100 Hold True
      scoreTolerance t1 `shouldBe` scoreTolerance t2

  describe "scoreToTier" $ do
    it "assigns tiers at the exact 20/40/60/80 boundaries" $ do
      scoreToTier 0 `shouldBe` Conservative
      scoreToTier 19 `shouldBe` Conservative
      scoreToTier 20 `shouldBe` Moderate
      scoreToTier 39 `shouldBe` Moderate
      scoreToTier 40 `shouldBe` Balanced
      scoreToTier 59 `shouldBe` Balanced
      scoreToTier 60 `shouldBe` Growth
      scoreToTier 79 `shouldBe` Growth
      scoreToTier 80 `shouldBe` Aggressive
      scoreToTier 100 `shouldBe` Aggressive

  describe "tierToAllocation" $ do
    it "returns the expected fixed allocation for each tier" $ do
      tierToAllocation Conservative `shouldBe` AllocationTarget 20 55 0 25
      tierToAllocation Moderate `shouldBe` AllocationTarget 40 45 5 10
      tierToAllocation Balanced `shouldBe` AllocationTarget 60 30 5 5
      tierToAllocation Growth `shouldBe` AllocationTarget 80 15 5 0
      tierToAllocation Aggressive `shouldBe` AllocationTarget 90 0 10 0

    it "sums to 100 with non-negative components for every RiskTier" $ do
      let valid :: AllocationTarget -> Bool
          valid a =
            a.equitiesPct >= 0
              && a.fixedIncomePct >= 0
              && a.alternativesPct >= 0
              && a.cashPct >= 0
              && a.equitiesPct + a.fixedIncomePct + a.alternativesPct + a.cashPct == 100
      mapM_ (\t -> tierToAllocation t `shouldSatisfy` valid) [minBound .. maxBound]

  describe "evaluate" $ do
    it "caps riskScore by capacity when capacity < tolerance" $ do
      let ev = evaluate (mkCapacity 2 1) (mkTolerance Advanced BuyMore)
      ev.capacityScore `shouldBe` 14
      ev.toleranceScore `shouldBe` 100
      ev.riskScore `shouldBe` 14
      ev.riskTier `shouldBe` Conservative
      ev.targetAllocation `shouldBe` tierToAllocation Conservative

    it "caps riskScore by tolerance when tolerance < capacity" $ do
      let ev = evaluate (mkCapacity 20 12) (mkTolerance Beginner SellSome)
      ev.capacityScore `shouldBe` 100
      ev.toleranceScore `shouldBe` 25
      ev.riskScore `shouldBe` 25
      ev.riskTier `shouldBe` Moderate
      ev.targetAllocation `shouldBe` tierToAllocation Moderate

    it "produces Aggressive when both capacity and tolerance are high" $ do
      let ev = evaluate (mkCapacity 15 7) (mkTolerance Intermediate BuyMore)
      ev.capacityScore `shouldBe` 100
      ev.toleranceScore `shouldBe` 85
      ev.riskScore `shouldBe` 85
      ev.riskTier `shouldBe` Aggressive
      ev.targetAllocation `shouldBe` AllocationTarget 90 0 10 0

    it "satisfies score invariants across arbitrary valid inputs" $
      property $ \yrs mos expIdx reactIdx ->
        let y = (abs yrs `mod` 60) + 1
            m = abs mos `mod` 121
            e = [minBound .. maxBound] !! (abs expIdx `mod` 3)
            r = [minBound .. maxBound] !! (abs reactIdx `mod` 4)
            ev = evaluate (mkCapacity y m) (mkTolerance e r)
            a = ev.targetAllocation
         in ev.capacityScore >= 0
              && ev.capacityScore <= 100
              && ev.toleranceScore >= 0
              && ev.toleranceScore <= 100
              && ev.riskScore == min ev.capacityScore ev.toleranceScore
              && ev.riskTier == scoreToTier ev.riskScore
              && a.equitiesPct + a.fixedIncomePct + a.alternativesPct + a.cashPct == 100
