module ApiDocsSpec (spec) where

import Control.Lens ((^.))
import Data.Aeson (Value, decode, object, (.=))
import qualified Data.HashMap.Strict.InsOrd as IOHM
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust)
import Data.OpenApi
import Data.Proxy (Proxy (..))
import Data.Time (UTCTime (..), fromGregorian)
import qualified Data.UUID as UUID
import Test.Hspec

import Api (Health (..))
import ApiDocs (apiSpec, apiSpecJson)
import ApiError (ApiError (..))
import AuthDTO
import ExpenseDTO
import FxDTO
import HoldingDTO
import InvestorProfileDTO
import NetWorthDTO
import PreferencesDTO
import ProfileDTO

pathOps :: PathItem -> [Operation]
pathOps pi = catMaybes [pi ^. get, pi ^. post, pi ^. put, pi ^. patch, pi ^. delete]

spec :: Spec
spec = describe "ApiDocs (OpenAPI 3 specification)" $ do
  let day = fromGregorian 2026 12 6
      ts = UTCTime day 0
      uid = UUID.fromWords 1 2 3 4

  describe "apiSpec metadata and structure" $ do
    it "has expected title, version, server, ApiError schema, and sessionCookie security scheme" $ do
      (apiSpec ^. info . title) `shouldBe` "Wanaka Personal Financial API"
      (apiSpec ^. info . version) `shouldBe` "0.1.0.0"
      IOHM.member "ApiError" (apiSpec ^. components . schemas) `shouldBe` True
      let SecurityDefinitions secDefs = apiSpec ^. components . securitySchemes
      IOHM.member "sessionCookie" secDefs `shouldBe` True

    it "serializes apiSpecJson as valid JSON" $ do
      (decode apiSpecJson :: Maybe Value) `shouldSatisfy` isJust

    it "assigns operationId, summary, and default ApiError response to every operation" $ do
      let allOps = concatMap pathOps (IOHM.elems (apiSpec ^. paths))
      length allOps `shouldBe` 33
      mapM_
        ( \op -> do
            (op ^. operationId) `shouldSatisfy` isJust
            (op ^. summary) `shouldSatisfy` isJust
            (op ^. responses . default_) `shouldSatisfy` isJust
        )
        allOps

    it "marks public endpoints without security and protected endpoints with sessionCookie" $ do
      let hasSessionSec op =
            any (\(SecurityRequirement m) -> IOHM.member "sessionCookie" m) (op ^. security)
          opsAt p = maybe [] pathOps (IOHM.lookup p (apiSpec ^. paths))
          publicPaths = ["/api/health", "/api/auth/login", "/api/auth/logout"]
          protectedPaths =
            [ "/api/auth/me",
              "/api/profile",
              "/api/assets",
              "/api/assets/{id}",
              "/api/assets/{id}/valuations",
              "/api/assets/{id}/valuations/{valuationId}",
              "/api/valuations",
              "/api/expenses",
              "/api/expenses/{id}",
              "/api/preferences",
              "/api/fx/rates",
              "/api/net-worth",
              "/api/investor-profile"
            ]
      mapM_
        ( \p -> do
            let ops = opsAt p
            ops `shouldSatisfy` (not . null)
            mapM_ (\op -> hasSessionSec op `shouldBe` False) ops
        )
        publicPaths
      mapM_
        ( \p -> do
            let ops = opsAt p
            ops `shouldSatisfy` (not . null)
            mapM_ (\op -> hasSessionSec op `shouldBe` True) ops
        )
        protectedPaths

  describe "ToJSON conformance against OpenAPI ToSchema (validateToJSON)" $ do
    it "validates Health, ApiError, and Auth DTOs" $ do
      validateToJSON (Health "ok") `shouldBe` []
      -- Note: openapi3's validateToJSON ignores nullable=true on required fields,
      -- so we validate non-null ApiError via validateToJSON and assert nullable=True directly.
      validateToJSON (ApiError "VALIDATION_FAILED" "Bad" (Just (object ["fields" .= object ["a" .= ("b" :: String)]]))) `shouldBe` []
      let errSchema = toSchema (Proxy :: Proxy ApiError)
      (errSchema ^. required) `shouldBe` ["errorCode", "errorMessage", "errorDetails"]
      case IOHM.lookup "errorDetails" (errSchema ^. properties) of
        Just (Inline s) -> (s ^. nullable) `shouldBe` Just True
        _ -> expectationFailure "expected inline errorDetails schema"
      validateToJSON (UserDTO "u1" "alice") `shouldBe` []
      validateToJSON (UserResponse (UserDTO "u1" "alice")) `shouldBe` []
      validateToJSON (LogoutResponse True) `shouldBe` []

    it "validates ProfileDTO and Preferences" $ do
      validateToJSON (ProfileDTO "Ada" "Lovelace" "ada@example.com" "" "" "female" "" "London") `shouldBe` []
      validateToJSON defaultPreferences `shouldBe` []

    it "validates HoldingDTO types (AssetDTO, ValuationDTO, HoldingKind)" $ do
      validateToJSON KindAsset `shouldBe` []
      validateToJSON KindLiability `shouldBe` []
      validateToJSON
        AssetDTO
          { key = uid,
            kind = KindAsset,
            name = "Checking",
            category = "bank_account",
            currency = "USD",
            notes = Just "Main",
            createdAt = ts,
            updatedAt = ts,
            currentValue = 1000.5,
            currentValueDate = day,
            previousValue = Just 900
          }
        `shouldBe` []
      validateToJSON
        ValuationDTO
          { key = uid,
            assetId = uid,
            value = 1000.5,
            valuedAt = day,
            note = Nothing,
            createdAt = ts
          }
        `shouldBe` []

    it "validates ExpenseDTO" $ do
      validateToJSON
        ExpenseDTO
          { key = uid,
            date = day,
            amount = 19.99,
            currency = "USD",
            category = "dining",
            description = Just "Lunch",
            createdAt = ts,
            updatedAt = ts
          }
        `shouldBe` []

    it "validates FxRates and NetWorthSummary" $ do
      validateToJSON (FxRates "USD" day "sample" (Map.fromList [("USD", 1.0), ("EUR", 0.92)])) `shouldBe` []
      validateToJSON
        NetWorthSummary
          { currency = "USD",
            asOf = Just day,
            totalAssets = 5000,
            totalLiabilities = 1000,
            netWorth = 4000,
            assetCount = 1,
            liabilityCount = 1,
            byCategory = [CategoryTotal KindAsset "cash" 5000 1],
            history = [NetWorthPoint day 5000 1000 4000],
            missingRates = [],
            fx = FxInfo day "sample"
          }
        `shouldBe` []

    it "validates InvestorProfileDTO and its sub-types" $ do
      validateToJSON
        InvestorProfileDTO
          { capacity = FinancialCapacity 10 6 20000 500 "USD",
            tolerance = RiskTolerance Intermediate 20 Hold False,
            capacityScore = 76,
            toleranceScore = 60,
            riskScore = 60,
            riskTier = Growth,
            targetAllocation = AllocationTarget 80 15 5 0,
            createdAt = ts,
            updatedAt = ts,
            reviewDueAt = ts,
            reviewRequired = False
          }
        `shouldBe` []
