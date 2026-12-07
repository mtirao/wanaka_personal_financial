-- | Pure pricing resolution, weight-unit normalization, and cross-store
-- cheapest-price comparison for shopping list items.
module ShoppingPricing
  ( isWeightUnit,
    toKgFactor,
    resolveItemPrices,
    normalizeUnitPrice,
    compareProductPrices,
    round2Sci,
    round4Sci,
  )
where

import Data.List (sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Scientific (Scientific, fromFloatDigits, toRealFloat)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.UUID (UUID)
import Rel8 (Result)

import Fx (toBase)
import FxDTO (FxRates (..))
import InvestorProfileDTO (fromText)
import NetWorthDTO (FxInfo (..))
import ShoppingDTO
import Tables (ShoppingList (..), ShoppingListItem (..), Store (..))

isWeightUnit :: PricingUnit -> Bool
isWeightUnit UnitEach = False
isWeightUnit _ = True

-- | Kilograms per 1 unit of a weight unit; Nothing for countable 'UnitEach'.
toKgFactor :: PricingUnit -> Maybe Double
toKgFactor UnitEach = Nothing
toKgFactor UnitKg = Just 1.0
toKgFactor UnitG = Just 0.001
toKgFactor UnitLb = Just 0.45359237
toKgFactor UnitOz = Just 0.028349523125

-- | Derive the missing price field from quantity when only one of unitPrice or
-- totalPrice is provided. unitPrice keeps up to 4 decimals (needed for g/oz);
-- totalPrice is rounded to 2 decimal places.
resolveItemPrices ::
  Scientific ->
  Maybe Scientific ->
  Maybe Scientific ->
  (Maybe Scientific, Maybe Scientific)
resolveItemPrices qty mUnit mTotal
  | qty <= 0 = (mUnit, mTotal)
  | otherwise = case (mUnit, mTotal) of
      (Just u, Just t) -> (Just (round4Sci u), Just (round2Sci t))
      (Just u, Nothing) -> (Just (round4Sci u), Just (round2Sci (u * qty)))
      (Nothing, Just t) ->
        let u = fromRational (toRational t / toRational qty) :: Double
         in (Just (round4Sci (fromFloatDigits u)), Just (round2Sci t))
      (Nothing, Nothing) -> (Nothing, Nothing)

-- | Convert a price-per-@unit@ into a comparable canonical unit:
-- weight units -> price per @kg@; countable items -> price per @unit@.
normalizeUnitPrice :: PricingUnit -> Double -> (Text, Double)
normalizeUnitPrice unit unitPrice = case toKgFactor unit of
  Just kgPerUnit -> ("kg", round2 (unitPrice / kgPerUnit))
  Nothing -> ("unit", round2 unitPrice)

data RawObs = RawObs
  { store :: StoreDTO,
    obs :: PriceObservationDTO,
    normUnit :: Text,
    createdAt :: UTCTime
  }

-- | Compare a product's purchased prices across stores (from completed lists),
-- converted to @currency@ via @fx@ and sorted cheapest-first by latest
-- normalized price.
compareProductPrices ::
  Text ->
  FxRates ->
  ProductDTO ->
  [(Store Result, ShoppingList Result, ShoppingListItem Result)] ->
  ProductPriceComparisonDTO
compareProductPrices targetCurrency fx prod rows =
  ProductPriceComparisonDTO
    { product = prod,
      currency = targetCurrency,
      normalizedUnit = canonicalUnit,
      cheapestStoreId = fmap (\s -> s.store.key) (listToMaybe summaries),
      stores = summaries,
      missingRates = Set.toAscList missing,
      fx = FxInfo {asOf = fx.asOf, source = fx.source}
    }
  where
    canonicalUnit =
      case [r.normUnit | r <- validObs] of
        (u : _) -> u
        [] -> if isWeightUnit prod.defaultUnit then "kg" else "unit"

    classified :: [Either Text RawObs]
    classified =
      [ classify st lst item
        | (st, lst, item) <- rows,
          lst.status == "completed",
          item.purchased,
          Just _ <- [item.unitPrice]
      ]

    classify :: Store Result -> ShoppingList Result -> ShoppingListItem Result -> Either Text RawObs
    classify st lst item =
      case toBase fx lst.currency of
        Nothing -> Left lst.currency
        Just factor ->
          let u = fromMaybe prod.defaultUnit (fromText item.unit)
              up = fromMaybe 0 item.unitPrice
              tp = fromMaybe (round2Sci (up * item.quantity)) item.totalPrice
              convertedUnitPrice = toRealFloat up * factor
              (nUnit, nPrice) = normalizeUnitPrice u convertedUnitPrice
           in Right
                RawObs
                  { store = storeToDTO st,
                    obs =
                      PriceObservationDTO
                        { shoppingListId = lst.shoppingListId,
                          date = lst.shoppingDate,
                          unit = u,
                          quantity = item.quantity,
                          unitPrice = up,
                          totalPrice = tp,
                          currency = lst.currency,
                          normalizedUnitPrice = nPrice
                        },
                    normUnit = nUnit,
                    createdAt = item.createdAt
                  }

    validObs = [r | Right r <- classified]
    missing = Set.fromList [c | Left c <- classified]

    byStore :: Map.Map UUID [RawObs]
    byStore = Map.fromListWith (++) [(r.store.key, [r]) | r <- validObs]

    summaries :: [StorePriceSummaryDTO]
    summaries = sortOn (\s -> (s.latestNormalizedPrice, s.store.name)) (mapMaybe buildSummary (Map.elems byStore))

    buildSummary :: [RawObs] -> Maybe StorePriceSummaryDTO
    buildSummary group =
      case NE.nonEmpty (sortOn (\r -> Down (r.obs.date, r.createdAt)) group) of
        Nothing -> Nothing
        Just sorted ->
          let latest = NE.head sorted
              prices = fmap (\r -> r.obs.normalizedUnitPrice) sorted
              cnt = length sorted
              avgPrice = round2 (sum prices / fromIntegral cnt)
           in Just
                StorePriceSummaryDTO
                  { store = latest.store,
                    latestNormalizedPrice = latest.obs.normalizedUnitPrice,
                    minNormalizedPrice = minimum prices,
                    avgNormalizedPrice = avgPrice,
                    observationCount = cnt,
                    lastPurchasedAt = latest.obs.date,
                    latestUnit = latest.obs.unit,
                    latestUnitPrice = latest.obs.unitPrice,
                    latestCurrency = latest.obs.currency,
                    observations = map (.obs) (NE.toList sorted)
                  }

storeToDTO :: Store Result -> StoreDTO
storeToDTO s =
  StoreDTO
    { key = s.storeId,
      name = s.name,
      address = s.address,
      latitude = s.latitude,
      longitude = s.longitude,
      createdAt = s.createdAt,
      updatedAt = s.updatedAt
    }

round2 :: Double -> Double
round2 x = fromIntegral (round (x * 100) :: Integer) / 100

round2Sci :: Scientific -> Scientific
round2Sci x = fromInteger (round (toRational x * 100)) / 100

round4Sci :: Scientific -> Scientific
round4Sci x = fromInteger (round (toRational x * 10000)) / 10000
