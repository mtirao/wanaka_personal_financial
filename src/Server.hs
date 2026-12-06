-- | Application wiring: request logging, JSON error envelope, session auth.
module Server (app) where

import Data.UUID (UUID)
import Hasql.Pool (Pool)
import Network.Wai.Middleware.RequestLogger (logStdoutDev)
import Servant

import Api
import ApiDocs (DocsAPI, apiSpec)
import ApiError (errorFormatters, jsonErrorMiddleware)
import AuthController
import ExpenseController
import HoldingController
import InvestorProfileController
import NetWorthController
import PreferenceController
import ProfileController
import Session (CurrentUser (..), SessionConfig, authHandler)

type FullAPI = DocsAPI :<|> API

fullApi :: Proxy FullAPI
fullApi = Proxy

app :: SessionConfig -> Pool -> Application
app cfg pool =
  logStdoutDev $
    jsonErrorMiddleware $
      serveWithContext
        fullApi
        (authHandler pool :. errorFormatters :. EmptyContext)
        (pure apiSpec :<|> server cfg pool)

-- | Same order as the @:<|>@ chains in Api. Session-protected handlers get the
-- 'CurrentUser'; data handlers take its id as the owner.
server :: SessionConfig -> Pool -> Server API
server cfg pool =
  pure (Health "ok")
    :<|> authServer
    :<|> profileServer
    :<|> assetsServer
    :<|> expensesServer
    :<|> preferencesServer
    :<|> allValuationsServer
    :<|> fxServer
    :<|> netWorthServer
    :<|> investorProfileServer
  where
    authServer :: Server AuthAPI
    authServer = loginHandler pool cfg :<|> logoutHandler pool cfg :<|> meHandler

    profileServer :: CurrentUser -> Server ProfileAPI
    profileServer cu =
      getProfileHandler pool cu.userId
        :<|> createProfileHandler pool cu.userId
        :<|> updateProfileHandler pool cu.userId

    assetsServer :: CurrentUser -> Server AssetsAPI
    assetsServer cu =
      listAssetsHandler pool o
        :<|> createAssetHandler pool o
        :<|> getAssetHandler pool o
        :<|> updateAssetHandler pool o
        :<|> patchAssetHandler pool o
        :<|> deleteAssetHandler pool o
        :<|> valuationsServer cu
      where
        o = cu.userId

    valuationsServer :: CurrentUser -> UUID -> Server ValuationsAPI
    valuationsServer cu aid =
      listValuationsHandler pool o aid
        :<|> createValuationHandler pool o aid
        :<|> getValuationHandler pool o aid
        :<|> updateValuationHandler pool o aid
        :<|> patchValuationHandler pool o aid
        :<|> deleteValuationHandler pool o aid
      where
        o = cu.userId

    expensesServer :: CurrentUser -> Server ExpensesAPI
    expensesServer cu =
      listExpensesHandler pool o
        :<|> createExpenseHandler pool o
        :<|> getExpenseHandler pool o
        :<|> updateExpenseHandler pool o
        :<|> patchExpenseHandler pool o
        :<|> deleteExpenseHandler pool o
      where
        o = cu.userId

    preferencesServer :: CurrentUser -> Server PreferencesAPI
    preferencesServer cu =
      getPreferencesHandler pool cu.userId
        :<|> putPreferencesHandler pool cu.userId
        :<|> patchPreferencesHandler pool cu.userId

    allValuationsServer :: CurrentUser -> Server AllValuationsAPI
    allValuationsServer cu = listAllValuationsHandler pool cu.userId

    fxServer :: CurrentUser -> Server FxAPI
    fxServer _ = fxRatesHandler

    netWorthServer :: CurrentUser -> Server NetWorthAPI
    netWorthServer cu = netWorthHandler pool cu.userId

    investorProfileServer :: CurrentUser -> Server InvestorProfileAPI
    investorProfileServer cu =
      getInvestorProfileHandler pool cu.userId
        :<|> assessInvestorProfileHandler pool cu.userId
