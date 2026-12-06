module FxSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Time (fromGregorian)
import Test.Hspec

import Fx (ratesFor, sampleSource, toBase)
import FxDTO (FxRates (..))

approx :: Double -> Double -> Bool
approx expected actual = abs (expected - actual) < 1e-9

spec :: Spec
spec = describe "Fx" $ do
  let today = fromGregorian 2026 12 6

  describe "ratesFor" $ do
    it "returns all 10 sample currencies with USD = 1.0 when base is USD" $ do
      let fx = ratesFor "USD" today
      fx.base `shouldBe` "USD"
      fx.asOf `shouldBe` today
      fx.source `shouldBe` sampleSource
      Map.size fx.rates `shouldBe` 10
      Map.lookup "USD" fx.rates `shouldBe` Just 1.0
      Map.lookup "EUR" fx.rates `shouldBe` Just 0.92
      Map.lookup "GBP" fx.rates `shouldBe` Just 0.79
      Map.lookup "JPY" fx.rates `shouldBe` Just 150.0
      Map.lookup "ARS" fx.rates `shouldBe` Just 1050.0

    it "re-bases rates cleanly to another supported currency (EUR)" $ do
      let fx = ratesFor "EUR" today
      fx.base `shouldBe` "EUR"
      Map.size fx.rates `shouldBe` 10
      Map.lookup "EUR" fx.rates `shouldSatisfy` maybe False (approx 1.0)
      Map.lookup "USD" fx.rates `shouldSatisfy` maybe False (approx (1.0 / 0.92))
      Map.lookup "GBP" fx.rates `shouldSatisfy` maybe False (approx (0.79 / 0.92))

    it "preserves cross-currency ratios regardless of base" $ do
      let usd = ratesFor "USD" today
          jpy = ratesFor "JPY" today
      case (Map.lookup "EUR" usd.rates, Map.lookup "GBP" usd.rates, Map.lookup "EUR" jpy.rates, Map.lookup "GBP" jpy.rates) of
        (Just eu, Just gu, Just ej, Just gj) -> (eu / gu) `shouldSatisfy` approx (ej / gj)
        _ -> expectationFailure "expected EUR and GBP in both rate tables"

    it "returns an empty rates map for an unknown or lowercase base" $ do
      let unknown = ratesFor "ZZZ" today
          lower = ratesFor "usd" today
          empty = ratesFor "" today
      unknown.base `shouldBe` "ZZZ"
      unknown.asOf `shouldBe` today
      unknown.source `shouldBe` sampleSource
      unknown.rates `shouldBe` Map.empty
      lower.rates `shouldBe` Map.empty
      empty.rates `shouldBe` Map.empty

  describe "toBase" $ do
    it "returns Just 1 when converting from the base currency itself" $ do
      let fx = ratesFor "USD" today
      toBase fx "USD" `shouldBe` Just 1.0

    it "returns Just 1 for the base currency even when the base is unknown (empty rates)" $ do
      let fx = ratesFor "ZZZ" today
      toBase fx "ZZZ" `shouldBe` Just 1.0

    it "returns reciprocal of rate for known foreign currencies" $ do
      let fx = ratesFor "USD" today
      toBase fx "EUR" `shouldSatisfy` maybe False (approx (1 / 0.92))
      toBase fx "JPY" `shouldSatisfy` maybe False (approx (1 / 150.0))

    it "returns Nothing for unknown currencies" $ do
      let fx = ratesFor "USD" today
      toBase fx "ZZZ" `shouldBe` Nothing
      toBase fx "" `shouldBe` Nothing

    it "returns Nothing for non-positive rates (guards against division by zero)" $ do
      let broken =
            FxRates
              { base = "USD",
                asOf = today,
                source = "test",
                rates = Map.fromList [("ZERO", 0.0), ("NEG", -2.5), ("OK", 2.0)]
              }
      toBase broken "ZERO" `shouldBe` Nothing
      toBase broken "NEG" `shouldBe` Nothing
      toBase broken "OK" `shouldBe` Just 0.5

    it "satisfies round-trip base -> foreign -> base == 1" $ do
      let usdFx = ratesFor "USD" today
          eurFx = ratesFor "EUR" today
      case (toBase eurFx "USD", toBase usdFx "EUR") of
        (Just usdToEur, Just eurToUsd) -> (usdToEur * eurToUsd) `shouldSatisfy` approx 1.0
        _ -> expectationFailure "expected both USD/EUR conversion factors"
