-- | Builds the net-worth summary from a user's assets/debts and all their
-- valuations (ported from wanaka_bff's WanakaBff.NetWorth):
--
-- * totals and 'byCategory' use each item's current value (latest @valuedAt@,
--   ties: latest created), converted to the summary currency;
-- * 'history' has one point per date on which any valuation exists; on each
--   date every item counts at its latest valuation on or before that date
--   (0 before its first);
-- * every amount uses today's rates; items in a currency without a rate are
--   left out of everything and their currency is listed in 'missingRates'.
module NetWorth (summarize) where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Scientific (toRealFloat)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (Day)
import Rel8 (Result)

import FxDTO (FxRates (..))
import Fx (toBase)
import HoldingDTO (HoldingKind (..), kindFromText)
import NetWorthDTO
import Tables (Asset (..), Valuation (..))

data Item = Item
  { kind :: HoldingKind,
    category :: Text,
    factor :: Double,
    history :: [(Day, Double)] -- ^ newest first
  }

summarize :: Text -> FxRates -> [Asset Result] -> [Valuation Result] -> NetWorthSummary
summarize currency fx assets valuations =
  NetWorthSummary
    { currency = currency,
      asOf = if null dates then Nothing else Just (last dates),
      totalAssets = round2 assetsTotal,
      totalLiabilities = round2 debtsTotal,
      netWorth = round2 (assetsTotal - debtsTotal),
      assetCount = length [() | i <- items, i.kind == KindAsset],
      liabilityCount = length [() | i <- items, i.kind == KindLiability],
      byCategory = sortOn (Down . (.value)) (map categoryTotal (Map.elems byCat)),
      history = map point dates,
      missingRates = Set.toAscList missing,
      fx = FxInfo {asOf = fx.asOf, source = fx.source}
    }
  where
    byAsset =
      Map.fromListWith (++) [(v.assetId, [v]) | v <- valuations]

    -- (item, or the currency it lacks a rate for)
    classified = map classify assets
    classify :: Asset Result -> Either Text Item
    classify a = case toBase fx a.currency of
      Nothing -> Left a.currency
      Just f ->
        let vals = sortOn (\v -> Down (v.valuedAt, v.createdAt)) (fromMaybe [] (Map.lookup a.assetId byAsset))
         in Right
              Item
                { kind = fromMaybe KindAsset (kindFromText a.kind),
                  category = a.category,
                  factor = f,
                  history = [(v.valuedAt, toRealFloat v.value) | v <- vals]
                }
    items = [i | Right i <- classified]
    missing = Set.fromList [c | Left c <- classified]

    current :: Item -> Double
    current i = maybe 0 snd (listToMaybe i.history) * i.factor
    (assetsTotal, debtsTotal) = splitSum current

    splitSum :: (Item -> Double) -> (Double, Double)
    splitSum f =
      foldr
        (\i (a, l) -> if i.kind == KindLiability then (a, l + f i) else (a + f i, l))
        (0, 0)
        items

    byCat = Map.fromListWith (flip (++)) [(i.category, [i]) | i <- items]
    categoryTotal :: [Item] -> CategoryTotal
    categoryTotal group =
      CategoryTotal
        { kind = maybe KindAsset (.kind) (listToMaybe group),
          category = maybe "" (.category) (listToMaybe group),
          value = round2 (sum (map current group)),
          count = length group
        }

    dates :: [Day]
    dates = Set.toAscList (Set.fromList (concatMap (map fst . (.history)) items))

    point :: Day -> NetWorthPoint
    point d =
      let (a, l) = splitSum (\i -> valueOn d i * i.factor)
       in NetWorthPoint {date = d, assets = round2 a, liabilities = round2 l, netWorth = round2 (a - l)}

    valueOn :: Day -> Item -> Double
    valueOn d i = fromMaybe 0 (listToMaybe (mapMaybe (\(day, v) -> if day <= d then Just v else Nothing) i.history))

round2 :: Double -> Double
round2 x = fromIntegral (round (x * 100) :: Integer) / 100
