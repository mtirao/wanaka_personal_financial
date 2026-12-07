-- | Application wiring: request logging, JSON error envelope, session auth,
-- and optional static SPA serving.
module Server (app, appWithoutLogging, appWithStatic, appWithStaticWithoutLogging) where

import Data.Text (Text)
import Data.UUID (UUID)
import Hasql.Pool (Pool)
import Network.Wai.Middleware.RequestLogger (logStdout, logStdoutDev)
import Servant

import Api
import ApiDocs (DocsAPI, apiSpec)
import ApiError (errorFormatters, jsonErrorMiddleware)
import AuthController
import ExpenseController
import HoldingController
import InvestorProfileController
import NetWorthController
import NudgeController
import PreferenceController
import ProfileController
import Session (CurrentUser (..), SessionConfig, authHandler)
import ShoppingController
import StaticSpa (spaMiddleware)

type FullAPI = DocsAPI :<|> API

fullApi :: Proxy FullAPI
fullApi = Proxy

app :: SessionConfig -> Pool -> Application
app = appWithStatic Nothing

appWithoutLogging :: SessionConfig -> Pool -> Application
appWithoutLogging = appWithStaticWithoutLogging Nothing

appWithStatic :: Maybe FilePath -> SessionConfig -> Pool -> Application
appWithStatic mStaticDir cfg pool =
  logger (appWithStaticWithoutLogging mStaticDir cfg pool)
  where
    logger = case mStaticDir of
      Just _ -> logStdout
      Nothing -> logStdoutDev

appWithStaticWithoutLogging :: Maybe FilePath -> SessionConfig -> Pool -> Application
appWithStaticWithoutLogging mStaticDir cfg pool =
  spaMiddleware mStaticDir $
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
    :<|> storesServer
    :<|> productsServer
    :<|> shoppingListsServer
    :<|> nudgesServer
  where
    -- Recording information (creating or changing assets, debts, valuations and
    -- expenses) needs an investor profile assessed within the last year. Reads and
    -- deletes don't, nor do the profile, preferences and the assessment itself.
    gate :: Text -> Handler ()
    gate = requireCurrentInvestorProfile pool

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
        :<|> (\r -> gate o >> createAssetHandler pool o r)
        :<|> getAssetHandler pool o
        :<|> (\i r -> gate o >> updateAssetHandler pool o i r)
        :<|> (\i r -> gate o >> patchAssetHandler pool o i r)
        :<|> deleteAssetHandler pool o
        :<|> valuationsServer cu
      where
        o = cu.userId

    valuationsServer :: CurrentUser -> UUID -> Server ValuationsAPI
    valuationsServer cu aid =
      listValuationsHandler pool o aid
        :<|> (\r -> gate o >> createValuationHandler pool o aid r)
        :<|> getValuationHandler pool o aid
        :<|> (\v r -> gate o >> updateValuationHandler pool o aid v r)
        :<|> (\v r -> gate o >> patchValuationHandler pool o aid v r)
        :<|> deleteValuationHandler pool o aid
      where
        o = cu.userId

    expensesServer :: CurrentUser -> Server ExpensesAPI
    expensesServer cu =
      listExpensesHandler pool o
        :<|> (\r -> gate o >> createExpenseHandler pool o r)
        :<|> getExpenseHandler pool o
        :<|> (\i r -> gate o >> updateExpenseHandler pool o i r)
        :<|> (\i r -> gate o >> patchExpenseHandler pool o i r)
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

    storesServer :: CurrentUser -> Server StoresAPI
    storesServer cu =
      listStoresHandler pool o
        :<|> (\r -> gate o >> createStoreHandler pool o r)
        :<|> getStoreHandler pool o
        :<|> (\i r -> gate o >> updateStoreHandler pool o i r)
        :<|> (\i r -> gate o >> patchStoreHandler pool o i r)
        :<|> deleteStoreHandler pool o
      where
        o = cu.userId

    productsServer :: CurrentUser -> Server ProductsAPI
    productsServer cu =
      listProductsHandler pool o
        :<|> (\r -> gate o >> createProductHandler pool o r)
        :<|> getProductHandler pool o
        :<|> (\i r -> gate o >> updateProductHandler pool o i r)
        :<|> (\i r -> gate o >> patchProductHandler pool o i r)
        :<|> deleteProductHandler pool o
        :<|> productPricesHandler pool o
      where
        o = cu.userId

    shoppingListsServer :: CurrentUser -> Server ShoppingListsAPI
    shoppingListsServer cu =
      listShoppingListsHandler pool o
        :<|> (\r -> gate o >> createShoppingListHandler pool o r)
        :<|> getShoppingListHandler pool o
        :<|> (\i r -> gate o >> updateShoppingListHandler pool o i r)
        :<|> (\i r -> gate o >> patchShoppingListHandler pool o i r)
        :<|> deleteShoppingListHandler pool o
        :<|> (\i -> gate o >> completeShoppingListHandler pool o i)
        :<|> (\i -> gate o >> reopenShoppingListHandler pool o i)
        :<|> shoppingListItemsServer cu
      where
        o = cu.userId

    shoppingListItemsServer :: CurrentUser -> UUID -> Server ShoppingListItemsAPI
    shoppingListItemsServer cu lid =
      (\r -> gate o >> createShoppingItemHandler pool o lid r)
        :<|> (\iid r -> gate o >> updateShoppingItemHandler pool o lid iid r)
        :<|> (\iid r -> gate o >> patchShoppingItemHandler pool o lid iid r)
        :<|> deleteShoppingItemHandler pool o lid
      where
        o = cu.userId

    -- Behavioral nudges & savings goal are ungated (like profile & preferences).
    nudgesServer :: CurrentUser -> Server NudgesAPI
    nudgesServer cu =
      getDashboardHandler pool o
        :<|> upsertGoalHandler pool o
        :<|> analyzeNudgesHandler pool o
        :<|> listHistoryHandler pool o
        :<|> resolveNudgeHandler pool o
      where
        o = cu.userId
