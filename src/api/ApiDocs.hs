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
