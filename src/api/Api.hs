-- | The Servant API, under @/api@. Paths and shapes are the ones the React app
-- already used with wanaka_bff. Every route except sign-in/out, @/api/health@
-- and the OpenAPI document needs the session cookie ('SessionAuth'); all data
-- belongs to the signed-in user.
module Api
  ( API,
    AuthAPI,
    ProfileAPI,
    AssetsAPI,
    ValuationsAPI,
    ExpensesAPI,
    PreferencesAPI,
    AllValuationsAPI,
    FxAPI,
    NetWorthAPI,
    HealthAPI,
    InvestorProfileAPI,
    StoresAPI,
    ProductsAPI,
    ShoppingListsAPI,
    ShoppingListItemsAPI,
    NudgesAPI,
    Health (..),
    api,
  )
where

import Data.Aeson (ToJSON)
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import GHC.Generics (Generic)
import Data.Time (Day)
import Data.UUID (UUID)
import Servant

import AuthController (CookieHeaders)
import AuthDTO
import ExpenseDTO (ExpenseDTO, ExpenseRequest, PatchExpenseRequest)
import FxDTO (FxRates)
import HoldingDTO
import InvestorProfileDTO (AssessmentRequest, InvestorProfileDTO)
import NetWorthDTO (NetWorthSummary)
import NudgeDTO
import PreferencesDTO (PatchPreferencesRequest, Preferences)
import ProfileDTO (ProfileDTO)
import Session (SessionAuth)
import ShoppingDTO

-- | Sign-in (sets the @wanaka_session@ cookie), sign-out (clears it), current user.
type AuthAPI =
  "login" :> ReqBody '[JSON] LoginRequest :> Post '[JSON] (CookieHeaders UserResponse)
    :<|> "logout" :> Header "Cookie" Text :> Post '[JSON] (CookieHeaders LogoutResponse)
    :<|> "me" :> SessionAuth :> Get '[JSON] UserResponse

-- | The signed-in user's profile: GET (404 until created), POST creates, PUT replaces.
type ProfileAPI =
  Get '[JSON] ProfileDTO
    :<|> ReqBody '[JSON] ProfileDTO :> PostNoContent
    :<|> ReqBody '[JSON] ProfileDTO :> PutNoContent

-- | Assets and debts (@kind@ asset | liability).
type AssetsAPI =
  QueryParam "kind" HoldingKind :> Get '[JSON] [AssetDTO]
    :<|> ReqBody '[JSON] CreateAssetRequest :> PostCreated '[JSON] AssetDTO
    :<|> Capture "id" UUID :> Get '[JSON] AssetDTO
    :<|> Capture "id" UUID :> ReqBody '[JSON] UpdateAssetRequest :> Put '[JSON] AssetDTO
    :<|> Capture "id" UUID :> ReqBody '[JSON] PatchAssetRequest :> Patch '[JSON] AssetDTO
    :<|> Capture "id" UUID :> DeleteNoContent
    :<|> Capture "id" UUID :> "valuations" :> ValuationsAPI

-- | The dated value history of one asset/debt.
type ValuationsAPI =
  Get '[JSON] [ValuationDTO]
    :<|> ReqBody '[JSON] ValuationRequest :> PostCreated '[JSON] ValuationDTO
    :<|> Capture "valuationId" UUID :> Get '[JSON] ValuationDTO
    :<|> Capture "valuationId" UUID :> ReqBody '[JSON] ValuationRequest :> Put '[JSON] ValuationDTO
    :<|> Capture "valuationId" UUID :> ReqBody '[JSON] PatchValuationRequest :> Patch '[JSON] ValuationDTO
    :<|> Capture "valuationId" UUID :> DeleteNoContent

-- | Day-to-day spending; @from@ / @to@ (YYYY-MM-DD, inclusive) are optional.
type ExpensesAPI =
  QueryParam "from" Day :> QueryParam "to" Day :> Get '[JSON] [ExpenseDTO]
    :<|> ReqBody '[JSON] ExpenseRequest :> PostCreated '[JSON] ExpenseDTO
    :<|> Capture "id" UUID :> Get '[JSON] ExpenseDTO
    :<|> Capture "id" UUID :> ReqBody '[JSON] ExpenseRequest :> Put '[JSON] ExpenseDTO
    :<|> Capture "id" UUID :> ReqBody '[JSON] PatchExpenseRequest :> Patch '[JSON] ExpenseDTO
    :<|> Capture "id" UUID :> DeleteNoContent

-- | The caller's preferences (defaults until first saved). PUT replaces, PATCH merges.
type PreferencesAPI =
  Get '[JSON] Preferences
    :<|> ReqBody '[JSON] Preferences :> Put '[JSON] Preferences
    :<|> ReqBody '[JSON] PatchPreferencesRequest :> Patch '[JSON] Preferences

-- | Every valuation of every item the caller owns (for aggregations like net worth).
type AllValuationsAPI = Get '[JSON] [ValuationDTO]

-- | The user's investor profile: GET (404 until the first assessment); PUT scores the
-- answers and creates or replaces it.
type InvestorProfileAPI =
  Get '[JSON] InvestorProfileDTO
    :<|> ReqBody '[JSON] AssessmentRequest :> Put '[JSON] InvestorProfileDTO

-- | Sample exchange rates re-based to @?base=@ (default USD).
type FxAPI = "rates" :> QueryParam "base" Text :> Get '[JSON] FxRates

-- | Net-worth summary in @?currency=@ (default USD).
type NetWorthAPI = QueryParam "currency" Text :> Get '[JSON] NetWorthSummary

-- | Stores where the user shops (optional coordinates from Apple MapKit).
type StoresAPI =
  Get '[JSON] [StoreDTO]
    :<|> ReqBody '[JSON] StoreRequest :> PostCreated '[JSON] StoreDTO
    :<|> Capture "id" UUID :> Get '[JSON] StoreDTO
    :<|> Capture "id" UUID :> ReqBody '[JSON] StoreRequest :> Put '[JSON] StoreDTO
    :<|> Capture "id" UUID :> ReqBody '[JSON] PatchStoreRequest :> Patch '[JSON] StoreDTO
    :<|> Capture "id" UUID :> DeleteNoContent

-- | Reusable product catalog + cross-store price comparison.
type ProductsAPI =
  QueryParam "q" Text :> Get '[JSON] [ProductDTO]
    :<|> ReqBody '[JSON] ProductRequest :> PostCreated '[JSON] ProductDTO
    :<|> Capture "id" UUID :> Get '[JSON] ProductDTO
    :<|> Capture "id" UUID :> ReqBody '[JSON] ProductRequest :> Put '[JSON] ProductDTO
    :<|> Capture "id" UUID :> ReqBody '[JSON] PatchProductRequest :> Patch '[JSON] ProductDTO
    :<|> Capture "id" UUID :> DeleteNoContent
    :<|> Capture "id" UUID :> "prices" :> QueryParam "currency" Text :> Get '[JSON] ProductPriceComparisonDTO

-- | Shopping lists tied to a store; completing a list creates/syncs an Expense.
type ShoppingListsAPI =
  QueryParam "status" ShoppingListStatus
    :> QueryParam "storeId" UUID
    :> QueryParam "from" Day
    :> QueryParam "to" Day
    :> Get '[JSON] [ShoppingListSummaryDTO]
    :<|> ReqBody '[JSON] CreateShoppingListRequest :> PostCreated '[JSON] ShoppingListDetailDTO
    :<|> Capture "id" UUID :> Get '[JSON] ShoppingListDetailDTO
    :<|> Capture "id" UUID :> ReqBody '[JSON] UpdateShoppingListRequest :> Put '[JSON] ShoppingListDetailDTO
    :<|> Capture "id" UUID :> ReqBody '[JSON] PatchShoppingListRequest :> Patch '[JSON] ShoppingListDetailDTO
    :<|> Capture "id" UUID :> QueryParam "deleteExpense" Bool :> DeleteNoContent
    :<|> Capture "id" UUID :> "complete" :> Post '[JSON] ShoppingListDetailDTO
    :<|> Capture "id" UUID :> "reopen" :> Post '[JSON] ShoppingListDetailDTO
    :<|> Capture "id" UUID :> "items" :> ShoppingListItemsAPI

-- | Items inside a shopping list.
type ShoppingListItemsAPI =
  ReqBody '[JSON] CreateShoppingItemRequest :> PostCreated '[JSON] ShoppingListItemDTO
    :<|> Capture "itemId" UUID :> ReqBody '[JSON] UpdateShoppingItemRequest :> Put '[JSON] ShoppingListItemDTO
    :<|> Capture "itemId" UUID :> ReqBody '[JSON] PatchShoppingItemRequest :> Patch '[JSON] ShoppingListItemDTO
    :<|> Capture "itemId" UUID :> DeleteNoContent

-- | Behavioral spending nudges and North Star savings goal (ungated by investor profile).
type NudgesAPI =
  Get '[JSON] NudgeDashboardDTO
    :<|> "goal" :> ReqBody '[JSON] UpsertNudgeGoalRequest :> Put '[JSON] NudgeGoalDTO
    :<|> "analyze" :> QueryParam "tzOffsetMinutes" Int :> QueryParam "lookbackDays" Int :> Post '[JSON] NudgePredictionDTO
    :<|> "history" :> QueryParam "limit" Int :> Get '[JSON] [NudgeLogDTO]
    :<|> Capture "id" UUID :> "resolve" :> ReqBody '[JSON] ResolveNudgeRequest :> Post '[JSON] NudgeLogDTO

type HealthAPI = Get '[JSON] Health

newtype Health = Health {status :: Text}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, ToSchema)

type API =
  "api" :> "health" :> HealthAPI
    :<|> "api" :> "auth" :> AuthAPI
    :<|> "api" :> "profile" :> SessionAuth :> ProfileAPI
    :<|> "api" :> "assets" :> SessionAuth :> AssetsAPI
    :<|> "api" :> "expenses" :> SessionAuth :> ExpensesAPI
    :<|> "api" :> "preferences" :> SessionAuth :> PreferencesAPI
    :<|> "api" :> "valuations" :> SessionAuth :> AllValuationsAPI
    :<|> "api" :> "fx" :> SessionAuth :> FxAPI
    :<|> "api" :> "net-worth" :> SessionAuth :> NetWorthAPI
    :<|> "api" :> "investor-profile" :> SessionAuth :> InvestorProfileAPI
    :<|> "api" :> "stores" :> SessionAuth :> StoresAPI
    :<|> "api" :> "products" :> SessionAuth :> ProductsAPI
    :<|> "api" :> "shopping-lists" :> SessionAuth :> ShoppingListsAPI
    :<|> "api" :> "nudges" :> SessionAuth :> NudgesAPI

api :: Proxy API
api = Proxy
