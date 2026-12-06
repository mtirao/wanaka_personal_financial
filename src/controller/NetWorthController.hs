-- | Exchange rates and the net-worth summary (formerly computed in wanaka_bff).
module NetWorthController (fxRatesHandler, netWorthHandler) where

import Control.Monad.IO.Class (liftIO)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (getCurrentTime, utctDay)
import Hasql.Pool (Pool)
import Servant (Handler)

import DbRun (runDb)
import Fx (ratesFor)
import FxDTO (FxRates)
import HoldingRepo (listAssets, listValuationsOfUser)
import NetWorth (summarize)
import NetWorthDTO (NetWorthSummary)

-- | @?base=@ defaults to USD.
fxRatesHandler :: Maybe Text -> Handler FxRates
fxRatesHandler base = ratesFor (fromMaybe "USD" base) . utctDay <$> liftIO getCurrentTime

-- | @?currency=@ defaults to USD.
netWorthHandler :: Pool -> Text -> Maybe Text -> Handler NetWorthSummary
netWorthHandler pool owner mCurrency = do
  let currency = fromMaybe "USD" mCurrency
  today <- utctDay <$> liftIO getCurrentTime
  assets <- runDb "ASSET" (listAssets owner Nothing pool)
  valuations <- runDb "VALUATION" (listValuationsOfUser owner pool)
  pure (summarize currency (ratesFor currency today) assets valuations)
