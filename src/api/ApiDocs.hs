{-# LANGUAGE RankNTypes #-}

-- | OpenAPI 3 specification derived from the Servant 'API' type.
module ApiDocs (DocsAPI, apiSpec, apiSpecJson) where

import Control.Lens (Traversal', at, ix, (&), (.~), (?~))
import Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.ByteString.Lazy as BL
import qualified Data.HashMap.Strict.InsOrd as IOHM
import Data.OpenApi
import Data.Text (Text)
import Network.HTTP.Media ((//))
import Servant
import Servant.OpenApi (toOpenApi)

import Api (api)
import ApiError (ApiError)

-- | Endpoint serving the spec itself (public).
type DocsAPI = "api" :> "openapi.json" :> Get '[JSON] OpenApi

apiSpec :: OpenApi
apiSpec =
  toOpenApi api
    & info . title .~ "Wanaka Personal Financial API"
    & info . version .~ "0.1.0.0"
    & info . description ?~ "Backend of the Personal Financial app: sign-in with a cookie session, profile, assets and debts with dated valuations, daily expenses, preferences, exchange rates, net worth and the investor profile (risk assessment). Data belongs to the signed-in user."
    & components . schemas . at "ApiError" ?~ toSchema (Proxy :: Proxy ApiError)
    & allOperations . responses . default_ ?~ Inline errorResponse
    & servers .~ ["http://localhost:4000"]
    & describe "/api/health" get "health" "Liveness check"
    & describe "/api/auth/login" post "login" "Sign in with username (or email) and password; sets the session cookie"
    & describe "/api/auth/logout" post "logout" "End the session and clear the cookie"
    & describe "/api/auth/me" get "me" "The signed-in user"
    & describe "/api/profile" get "getProfile" "The signed-in user's profile (404 until created)"
    & describe "/api/profile" post "createProfile" "Create the profile"
    & describe "/api/profile" put "updateProfile" "Replace the profile"
    & describe "/api/assets" get "listAssets" "List the user's assets and debts (optionally ?kind=asset|liability)"
    & describe "/api/assets" post "createAsset" "Create an asset or debt with its first valuation (403 without a current investor profile)"
    & describe "/api/assets/{id}" get "getAsset" "Get one asset or debt"
    & describe "/api/assets/{id}" put "updateAsset" "Replace name, category and notes (403 without a current investor profile)"
    & describe "/api/assets/{id}" patch "patchAsset" "Change some of name, category and notes (notes: null clears) (403 without a current investor profile)"
    & describe "/api/assets/{id}" delete "deleteAsset" "Delete an asset or debt and its valuations"
    & describe "/api/assets/{id}/valuations" get "listValuations" "List an item's valuations, newest first"
    & describe "/api/assets/{id}/valuations" post "createValuation" "Record a value on a date (one per date) (403 without a current investor profile)"
    & describe "/api/assets/{id}/valuations/{valuationId}" get "getValuation" "Get one valuation"
    & describe "/api/assets/{id}/valuations/{valuationId}" put "updateValuation" "Replace a valuation's value, date and note (403 without a current investor profile)"
    & describe "/api/assets/{id}/valuations/{valuationId}" patch "patchValuation" "Change some of value, date and note (note: null clears) (403 without a current investor profile)"
    & describe "/api/assets/{id}/valuations/{valuationId}" delete "deleteValuation" "Delete a valuation (not the last one)"
    & describe "/api/valuations" get "listAllValuations" "Every valuation of every item the user owns, newest first"
    & describe "/api/expenses" get "listExpenses" "List the user's expenses, newest first (optional ?from=&to=)"
    & describe "/api/expenses" post "createExpense" "Record an expense (403 without a current investor profile)"
    & describe "/api/expenses/{id}" get "getExpense" "Get one expense"
    & describe "/api/expenses/{id}" put "updateExpense" "Replace an expense (403 without a current investor profile)"
    & describe "/api/expenses/{id}" patch "patchExpense" "Change some fields of an expense (description: null clears) (403 without a current investor profile)"
    & describe "/api/expenses/{id}" delete "deleteExpense" "Delete an expense"
    & describe "/api/preferences" get "getPreferences" "The user's preferences (defaults until saved)"
    & describe "/api/preferences" put "putPreferences" "Replace the user's preferences"
    & describe "/api/preferences" patch "patchPreferences" "Change some of the user's preferences"
    & describe "/api/fx/rates" get "getFxRates" "Sample exchange rates re-based to ?base= (default USD)"
    & describe "/api/net-worth" get "getNetWorth" "Net-worth summary in ?currency= (default USD)"
    & describe "/api/investor-profile" get "getInvestorProfile" "The user's investor profile (404 until the first assessment); reviewDueAt = a year after the last one"
    & describe "/api/investor-profile" put "assessInvestorProfile" "Score a risk assessment and create or replace the investor profile"
    & describe "/api/stores" get "listStores" "List the user's saved stores"
    & describe "/api/stores" post "createStore" "Save a store with address and optional map coordinates (403 without a current investor profile)"
    & describe "/api/stores/{id}" get "getStore" "Get one store"
    & describe "/api/stores/{id}" put "updateStore" "Replace a store's details (403 without a current investor profile)"
    & describe "/api/stores/{id}" patch "patchStore" "Update some fields of a store (403 without a current investor profile)"
    & describe "/api/stores/{id}" delete "deleteStore" "Delete a store (409 if referenced by shopping lists)"
    & describe "/api/products" get "listProducts" "List or search (?q=) the user's product catalog"
    & describe "/api/products" post "createProduct" "Add a product to the catalog (403 without a current investor profile)"
    & describe "/api/products/{id}" get "getProduct" "Get one product"
    & describe "/api/products/{id}" put "updateProduct" "Replace a product's name, brand, presentation and default unit (403 without a current investor profile)"
    & describe "/api/products/{id}" patch "patchProduct" "Update some fields of a product (403 without a current investor profile)"
    & describe "/api/products/{id}" delete "deleteProduct" "Delete a product (409 if referenced by shopping lists)"
    & describe "/api/products/{id}/prices" get "getProductPrices" "Compare historical prices for a product across stores (cheapest first)"
    & describe "/api/shopping-lists" get "listShoppingLists" "List shopping lists (optional ?status=, ?storeId=, ?from=, ?to=)"
    & describe "/api/shopping-lists" post "createShoppingList" "Create a shopping list for a store (403 without a current investor profile)"
    & describe "/api/shopping-lists/{id}" get "getShoppingList" "Get a shopping list with its store and ordered items"
    & describe "/api/shopping-lists/{id}" put "updateShoppingList" "Replace a shopping list's header fields (403 without a current investor profile)"
    & describe "/api/shopping-lists/{id}" patch "patchShoppingList" "Update some header fields of a shopping list (403 without a current investor profile)"
    & describe "/api/shopping-lists/{id}" delete "deleteShoppingList" "Delete a shopping list (optional ?deleteExpense=true)"
    & describe "/api/shopping-lists/{id}/complete" post "completeShoppingList" "Complete a shopping list and create or update its linked expense (403 without a current investor profile)"
    & describe "/api/shopping-lists/{id}/reopen" post "reopenShoppingList" "Reopen a completed shopping list for editing (403 without a current investor profile)"
    & describe "/api/shopping-lists/{id}/items" post "createShoppingItem" "Add a product item to a shopping list (403 without a current investor profile)"
    & describe "/api/shopping-lists/{id}/items/{itemId}" put "updateShoppingItem" "Replace a shopping list item (403 without a current investor profile)"
    & describe "/api/shopping-lists/{id}/items/{itemId}" patch "patchShoppingItem" "Update quantity, prices, purchased state or notes on an item (403 without a current investor profile)"
    & describe "/api/shopping-lists/{id}/items/{itemId}" delete "deleteShoppingItem" "Remove an item from a shopping list"
    & describe "/api/nudges" get "getNudgeDashboard" "Behavioral nudges dashboard (North Star goal, stats, and recent nudges)"
    & describe "/api/nudges/goal" put "upsertNudgeGoal" "Create or update the North Star savings goal and monitored spending categories"
    & describe "/api/nudges/analyze" post "analyzeNudges" "Run predictive spending-window analysis over recent expenses and log a new nudge"
    & describe "/api/nudges/history" get "listNudgeHistory" "List logged behavioral nudges, newest first"
    & describe "/api/nudges/{id}/resolve" post "resolveNudge" "Resolve a pending nudge (avoided, spent, or dismissed) and credit rescued cash when avoided"

-- | Every error status returns the standard 'ApiError' envelope.
errorResponse :: Response
errorResponse =
  mempty
    & description .~ "Error response (any 4xx/5xx status)"
    & content
      .~ IOHM.fromList
        [("application" // "json", mempty & schema ?~ Ref (Reference "ApiError"))]

-- | Set operationId (used by client generators for method names) and summary.
describe :: FilePath -> Traversal' PathItem (Maybe Operation) -> Text -> Text -> OpenApi -> OpenApi
describe path method opId summ spec =
  spec
    & paths . ix path . method . traverse . operationId ?~ opId
    & paths . ix path . method . traverse . summary ?~ summ

-- | Pretty-printed JSON, used by the @--openapi@ CLI flag.
apiSpecJson :: BL.ByteString
apiSpecJson = encodePretty apiSpec
