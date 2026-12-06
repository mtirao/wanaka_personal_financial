-- | Exchange rates. These are FIXED SAMPLE RATES (the values wanaka_bff had in
-- its config), not market data; a real provider and caching belong here later.
module Fx (ratesFor, toBase, sampleSource) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (Day)

import FxDTO (FxRates (..))

sampleSource :: Text
sampleSource = "Sample rates (not market data)"

-- | Units of each currency per 1 USD.
perUsd :: Map.Map Text Double
perUsd =
  Map.fromList
    [ ("USD", 1.0),
      ("EUR", 0.92),
      ("GBP", 0.79),
      ("ARS", 1050.0),
      ("BRL", 5.4),
      ("MXN", 18.5),
      ("CAD", 1.38),
      ("AUD", 1.52),
      ("CHF", 0.88),
      ("JPY", 150.0)
    ]

-- | Rates re-based to @base@. An unknown base gets empty rates.
ratesFor :: Text -> Day -> FxRates
ratesFor base today =
  FxRates
    { base = base,
      asOf = today,
      source = sampleSource,
      rates = maybe Map.empty (\b -> Map.map (/ b) perUsd) (Map.lookup base perUsd)
    }

-- | Factor converting 1 unit of @from@ into the rates' base, if known.
toBase :: FxRates -> Text -> Maybe Double
toBase fx from
  | from == fx.base = Just 1
  | otherwise = case Map.lookup from fx.rates of
      Just r | r > 0 -> Just (1 / r)
      _ -> Nothing
