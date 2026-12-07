module ShoppingPricingSpec (spec) where

import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (Day, UTCTime (..), fromGregorian)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Rel8 (Result)
import Test.Hspec

import Fx (ratesFor)
import ShoppingDTO
import ShoppingPricing
import Tables (ShoppingList (..), ShoppingListItem (..), Store (..))

mkUuid :: Int -> UUID
mkUuid n = UUID.fromWords 0 0 0 (fromIntegral n)

mkTime :: Day -> Int -> UTCTime
mkTime d s = UTCTime d (fromIntegral s)

mkStore :: Int -> Text -> Store Result
mkStore n name =
  Store
    { storeId = mkUuid n,
      userId = "u1",
      name = name,
      address = Just ("123 " <> name <> " Ave"),
      latitude = Just 40.7,
      longitude = Just (-74.0),
      createdAt = mkTime (fromGregorian 2026 1 1) 0,
      updatedAt = mkTime (fromGregorian 2026 1 1) 0
    }

mkList :: Int -> Int -> Day -> Text -> Text -> ShoppingList Result
mkList lid sid d curr st =
  ShoppingList
    { shoppingListId = mkUuid lid,
      userId = "u1",
      storeId = mkUuid sid,
      title = Nothing,
      shoppingDate = d,
      currency = curr,
      category = "groceries",
      status = st,
      expenseId = Nothing,
      notes = Nothing,
      createdAt = mkTime d 0,
      updatedAt = mkTime d 0,
      completedAt = if st == "completed" then Just (mkTime d 10) else Nothing
    }

mkItem :: Int -> Int -> Int -> Text -> Scientific -> Maybe Scientific -> Maybe Scientific -> Bool -> Day -> ShoppingListItem Result
mkItem iid lid pid unit qty mUp mTp bought d =
  ShoppingListItem
    { itemId = mkUuid iid,
      shoppingListId = mkUuid lid,
      productId = mkUuid pid,
      unit = unit,
      quantity = qty,
      unitPrice = mUp,
      totalPrice = mTp,
      purchased = bought,
      notes = Nothing,
      position = 0,
      createdAt = mkTime d 0,
      updatedAt = mkTime d 0
    }

spec :: Spec
spec = describe "ShoppingPricing" $ do
  let today = fromGregorian 2026 12 6
      d1 = fromGregorian 2026 11 1
      d2 = fromGregorian 2026 11 15
      usdFx = ratesFor "USD" today
      appleProd =
        ProductDTO
          { key = mkUuid 100,
            name = "Honeycrisp Apples",
            brand = Just "Local Farm",
            presentation = Just "Bulk",
            defaultUnit = UnitKg,
            createdAt = mkTime d1 0,
            updatedAt = mkTime d1 0
          }

  describe "isWeightUnit and toKgFactor" $ do
    it "identifies weight units vs countable unit" $ do
      isWeightUnit UnitEach `shouldBe` False
      mapM_ (\u -> isWeightUnit u `shouldBe` True) [UnitKg, UnitG, UnitLb, UnitOz]
      toKgFactor UnitEach `shouldBe` Nothing
      toKgFactor UnitKg `shouldBe` Just 1.0
      toKgFactor UnitG `shouldBe` Just 0.001

  describe "resolveItemPrices" $ do
    it "computes totalPrice from quantity * unitPrice when totalPrice is omitted" $ do
      resolveItemPrices 1.5 (Just 4.20) Nothing `shouldBe` (Just 4.20, Just 6.30)

    it "computes unitPrice from totalPrice / quantity (up to 4 decimals for grams/oz)" $ do
      resolveItemPrices 2.5 Nothing (Just 10.00) `shouldBe` (Just 4.00, Just 10.00)
      resolveItemPrices 500 Nothing (Just 2.00) `shouldBe` (Just 0.004, Just 2.00)

    it "preserves both when both are given and returns Nothing/Nothing when neither is given" $ do
      resolveItemPrices 2 (Just 3.50) (Just 7.00) `shouldBe` (Just 3.50, Just 7.00)
      resolveItemPrices 2 Nothing Nothing `shouldBe` (Nothing, Nothing)

  describe "normalizeUnitPrice" $ do
    it "normalizes kg, g, lb, and oz to price per kg, and leaves unit as unit" $ do
      normalizeUnitPrice UnitEach 3.50 `shouldBe` ("unit", 3.50)
      normalizeUnitPrice UnitKg 5.00 `shouldBe` ("kg", 5.00)
      normalizeUnitPrice UnitG 0.006 `shouldBe` ("kg", 6.00)
      -- $2.27/lb ~= $5.00/kg
      let (uLb, pLb) = normalizeUnitPrice UnitLb 2.27
      uLb `shouldBe` "kg"
      abs (pLb - 5.00) `shouldSatisfy` (< 0.02)

  describe "compareProductPrices" $ do
    it "ranks stores cheapest-first across mixed weight units (kg vs g vs lb) and ignores open/unpurchased items" $ do
      let walmart = mkStore 1 "Walmart"
          costco = mkStore 2 "Costco"
          wholeFoods = mkStore 3 "Whole Foods"
          lWal = mkList 10 1 d1 "USD" "completed"
          lCos = mkList 11 2 d2 "USD" "completed"
          lWf = mkList 12 3 d2 "USD" "completed"
          lOpen = mkList 13 3 d2 "USD" "open"
          rows =
            [ -- Walmart: $5.00 / kg
              (walmart, lWal, mkItem 20 10 100 "kg" 2 (Just 5.00) (Just 10.00) True d1),
              -- Costco: $0.004 / g = $4.00 / kg (cheapest!)
              (costco, lCos, mkItem 21 11 100 "g" 500 (Just 0.004) (Just 2.00) True d2),
              -- Whole Foods: $3.00 / lb ~= $6.61 / kg
              (wholeFoods, lWf, mkItem 22 12 100 "lb" 1 (Just 3.00) (Just 3.00) True d2),
              -- Open list cheap decoy (must be ignored!)
              (wholeFoods, lOpen, mkItem 23 13 100 "kg" 1 (Just 0.50) (Just 0.50) True d2),
              -- Unpurchased decoy (must be ignored!)
              (walmart, lWal, mkItem 24 10 100 "kg" 1 (Just 0.10) (Just 0.10) False d2)
            ]
          cmp = compareProductPrices "USD" usdFx appleProd rows
      cmp.normalizedUnit `shouldBe` "kg"
      cmp.cheapestStoreId `shouldBe` Just costco.storeId
      map (\s -> s.store.name) cmp.stores `shouldBe` ["Costco", "Walmart", "Whole Foods"]
      map (.latestNormalizedPrice) cmp.stores `shouldBe` [4.00, 5.00, 6.61]
      cmp.missingRates `shouldBe` []

    it "tracks min, avg, and latest normalized price per store and lists missing FX currencies" $ do
      let walmart = mkStore 1 "Walmart"
          l1 = mkList 10 1 d1 "USD" "completed"
          l2 = mkList 11 1 d2 "USD" "completed"
          lBad = mkList 12 1 d2 "ZZZ" "completed"
          rows =
            [ (walmart, l1, mkItem 20 10 100 "kg" 1 (Just 4.00) (Just 4.00) True d1),
              (walmart, l2, mkItem 21 11 100 "kg" 1 (Just 6.00) (Just 6.00) True d2),
              (walmart, lBad, mkItem 22 12 100 "kg" 1 (Just 1.00) (Just 1.00) True d2)
            ]
          cmp = compareProductPrices "USD" usdFx appleProd rows
      cmp.missingRates `shouldBe` ["ZZZ"]
      case cmp.stores of
        [s] -> do
          s.latestNormalizedPrice `shouldBe` 6.00
          s.minNormalizedPrice `shouldBe` 4.00
          s.avgNormalizedPrice `shouldBe` 5.00
          s.observationCount `shouldBe` 2
          s.lastPurchasedAt `shouldBe` d2
        other -> expectationFailure ("expected 1 store summary, got " <> show (length other))
