module InvestorProfilePolicySpec (spec) where

import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Test.Hspec

import InvestorProfilePolicy (Standing (..), reviewDueAt, standing)

spec :: Spec
spec = describe "InvestorProfilePolicy" $ do
  describe "reviewDueAt" $ do
    it "adds one calendar year while preserving time of day" $ do
      let assessed = UTCTime (fromGregorian 2026 5 14) 45296
      reviewDueAt assessed `shouldBe` UTCTime (fromGregorian 2027 5 14) 45296

    it "clips leap day (29 Feb) to 28 Feb the next year" $ do
      let leapDay = UTCTime (fromGregorian 2024 2 29) 3600
      reviewDueAt leapDay `shouldBe` UTCTime (fromGregorian 2025 2 28) 3600

    it "keeps 28 Feb as 28 Feb entering a leap year" $ do
      let feb28 = UTCTime (fromGregorian 2023 2 28) 1234
      reviewDueAt feb28 `shouldBe` UTCTime (fromGregorian 2024 2 28) 1234

  describe "standing" $ do
    let assessed = UTCTime (fromGregorian 2025 6 1) 43200
        due = UTCTime (fromGregorian 2026 6 1) 43200

    it "returns Missing when never assessed" $ do
      standing due Nothing `shouldBe` Missing

    it "returns Current before the review due date (including 1 second prior)" $ do
      standing assessed (Just assessed) `shouldBe` Current due
      standing (addUTCTime (-1) due) (Just assessed) `shouldBe` Current due

    it "returns Expired at the exact review due instant (now == due)" $ do
      standing due (Just assessed) `shouldBe` Expired due

    it "returns Expired after the review due date" $ do
      standing (addUTCTime 1 due) (Just assessed) `shouldBe` Expired due

    it "handles leap-day assessment expiry on 28 Feb of the following year" $ do
      let leapAssessed = UTCTime (fromGregorian 2024 2 29) 1000
          leapDue = UTCTime (fromGregorian 2025 2 28) 1000
      standing (addUTCTime (-1) leapDue) (Just leapAssessed) `shouldBe` Current leapDue
      standing leapDue (Just leapAssessed) `shouldBe` Expired leapDue
