module DtoSpec (spec) where

import Data.Aeson (Value (..), decode, eitherDecode, encode, object, toJSON, (.=))
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import qualified Data.UUID as UUID
import Test.Hspec
import Web.HttpApiData (parseQueryParam)

import AuthDTO
import ExpenseDTO
import FxDTO
import HoldingDTO
import InvestorProfileDTO
import JsonOptions (renameKey)
import NetWorthDTO
import NudgeDTO
import PreferencesDTO
import ProfileDTO

spec :: Spec
spec = describe "DTOs and JSON contracts" $ do
  let day = fromGregorian 2026 12 6
      ts = UTCTime day 0
      uid = UUID.fromWords 1 2 3 4
      uid2 = UUID.fromWords 5 6 7 8

  describe "JsonOptions.renameKey" $ do
    it "renames key to id and leaves other field names untouched" $ do
      renameKey "key" `shouldBe` "id"
      renameKey "name" `shouldBe` "name"
      renameKey "assetId" `shouldBe` "assetId"

  describe "AuthDTO" $ do
    it "parses LoginRequest with username, email, and optional rememberMe" $ do
      eitherDecode "{\"username\":\"alice\",\"password\":\"pw\",\"rememberMe\":true}"
        `shouldBe` Right LoginRequest {username = Just "alice", email = Nothing, password = "pw", rememberMe = Just True}
      eitherDecode "{\"email\":\"a@b.com\",\"password\":\"pw\"}"
        `shouldBe` Right LoginRequest {username = Nothing, email = Just "a@b.com", password = "pw", rememberMe = Nothing}
      (eitherDecode "{\"username\":\"alice\"}" :: Either String LoginRequest) `shouldSatisfy` isLeft

    it "serializes UserDTO (key -> id), UserResponse, and LogoutResponse" $ do
      toJSON UserDTO {key = "u-1", username = "alice"}
        `shouldBe` object ["id" .= ("u-1" :: String), "username" .= ("alice" :: String)]
      toJSON (UserResponse UserDTO {key = "u-1", username = "alice"})
        `shouldBe` object ["user" .= object ["id" .= ("u-1" :: String), "username" .= ("alice" :: String)]]
      toJSON (LogoutResponse True) `shouldBe` object ["ok" .= True]

  describe "ProfileDTO" $ do
    let sampleProfile =
          ProfileDTO
            { firstName = "Ada",
              lastName = "Lovelace",
              email = "ada@example.com",
              cellPhone = "+1 555 0100",
              phone = "",
              gender = "female",
              address = "12 St James Sq",
              city = "London"
            }

    it "uses lowercase JSON keys and round-trips cleanly" $ do
      toJSON sampleProfile
        `shouldBe` object
          [ "firstname" .= ("Ada" :: String),
            "lastname" .= ("Lovelace" :: String),
            "email" .= ("ada@example.com" :: String),
            "cellphone" .= ("+1 555 0100" :: String),
            "phone" .= ("" :: String),
            "gender" .= ("female" :: String),
            "address" .= ("12 St James Sq" :: String),
            "city" .= ("London" :: String)
          ]
      decode (encode sampleProfile) `shouldBe` Just sampleProfile

    it "fails to parse when any of the 8 required fields is missing" $ do
      (eitherDecode "{\"firstname\":\"Ada\"}" :: Either String ProfileDTO) `shouldSatisfy` isLeft

  describe "PreferencesDTO" $ do
    it "defaults baseCurrency to USD" $ do
      defaultPreferences `shouldBe` Preferences {baseCurrency = "USD"}

    it "round-trips Preferences and parses PatchPreferencesRequest" $ do
      decode (encode (Preferences "EUR")) `shouldBe` Just (Preferences "EUR")
      (eitherDecode "{}" :: Either String Preferences) `shouldSatisfy` isLeft
      eitherDecode "{}" `shouldBe` Right (PatchPreferencesRequest Nothing)
      eitherDecode "{\"baseCurrency\":null}" `shouldBe` Right (PatchPreferencesRequest Nothing)
      eitherDecode "{\"baseCurrency\":\"GBP\"}" `shouldBe` Right (PatchPreferencesRequest (Just "GBP"))

  describe "HoldingDTO" $ do
    it "converts HoldingKind to/from text, JSON, and HTTP query params" $ do
      kindToText KindAsset `shouldBe` "asset"
      kindToText KindLiability `shouldBe` "liability"
      kindFromText "asset" `shouldBe` Just KindAsset
      kindFromText "liability" `shouldBe` Just KindLiability
      kindFromText "debt" `shouldBe` Nothing

      toJSON KindAsset `shouldBe` String "asset"
      toJSON KindLiability `shouldBe` String "liability"
      eitherDecode "\"asset\"" `shouldBe` Right KindAsset
      eitherDecode "\"liability\"" `shouldBe` Right KindLiability
      (eitherDecode "\"other\"" :: Either String HoldingKind) `shouldSatisfy` isLeft

      parseQueryParam "asset" `shouldBe` Right KindAsset
      parseQueryParam "liability" `shouldBe` Right KindLiability
      (parseQueryParam "bad" :: Either Text HoldingKind) `shouldSatisfy` isLeft

    it "partitions ownedCategories (8) and debtCategories (6) disjointly" $ do
      length ownedCategories `shouldBe` 8
      length debtCategories `shouldBe` 6
      categoriesFor KindAsset `shouldBe` ownedCategories
      categoriesFor KindLiability `shouldBe` debtCategories
      Set.intersection (Set.fromList ownedCategories) (Set.fromList debtCategories) `shouldBe` Set.empty

    it "serializes AssetDTO and ValuationDTO with id instead of key" $ do
      let a =
            AssetDTO
              { key = uid,
                kind = KindAsset,
                name = "Savings",
                category = "bank_account",
                currency = "USD",
                notes = Nothing,
                createdAt = ts,
                updatedAt = ts,
                currentValue = 1234.5,
                currentValueDate = day,
                previousValue = Just 1000
              }
          v =
            ValuationDTO
              { key = uid2,
                assetId = uid,
                value = 1234.5,
                valuedAt = day,
                note = Just "initial",
                createdAt = ts
              }
      toJSON a
        `shouldBe` object
          [ "id" .= uid,
            "kind" .= ("asset" :: String),
            "name" .= ("Savings" :: String),
            "category" .= ("bank_account" :: String),
            "currency" .= ("USD" :: String),
            "notes" .= Null,
            "createdAt" .= ts,
            "updatedAt" .= ts,
            "currentValue" .= (1234.5 :: Double),
            "currentValueDate" .= day,
            "previousValue" .= (1000 :: Int)
          ]
      toJSON v
        `shouldBe` object
          [ "id" .= uid2,
            "assetId" .= uid,
            "value" .= (1234.5 :: Double),
            "valuedAt" .= day,
            "note" .= ("initial" :: String),
            "createdAt" .= ts
          ]

    it "distinguishes absent vs null vs string for PatchAssetRequest.notes (.:!)" $ do
      eitherDecode "{}"
        `shouldBe` Right PatchAssetRequest {name = Nothing, category = Nothing, notes = Nothing}
      eitherDecode "{\"notes\":null}"
        `shouldBe` Right PatchAssetRequest {name = Nothing, category = Nothing, notes = Just Nothing}
      eitherDecode "{\"notes\":\"updated\",\"name\":\"New\"}"
        `shouldBe` Right PatchAssetRequest {name = Just "New", category = Nothing, notes = Just (Just "updated")}

    it "distinguishes absent vs null vs string for PatchValuationRequest.note (.:!)" $ do
      eitherDecode "{}"
        `shouldBe` Right PatchValuationRequest {value = Nothing, valuedAt = Nothing, note = Nothing}
      eitherDecode "{\"note\":null}"
        `shouldBe` Right PatchValuationRequest {value = Nothing, valuedAt = Nothing, note = Just Nothing}
      eitherDecode "{\"note\":\"revised\",\"value\":42.5}"
        `shouldBe` Right PatchValuationRequest {value = Just 42.5, valuedAt = Nothing, note = Just (Just "revised")}

  describe "ExpenseDTO" $ do
    it "exposes all 12 expense categories" $ do
      length expenseCategories `shouldBe` 12
      expenseCategories
        `shouldBe` [ "groceries",
                     "dining",
                     "transportation",
                     "entertainment",
                     "fitness",
                     "housing",
                     "utilities",
                     "health",
                     "shopping",
                     "education",
                     "travel",
                     "other"
                   ]

    it "distinguishes absent vs null vs string for PatchExpenseRequest.description and spentTime (.:!)" $ do
      eitherDecode "{}"
        `shouldBe` Right PatchExpenseRequest {date = Nothing, spentTime = Nothing, amount = Nothing, currency = Nothing, category = Nothing, description = Nothing}
      eitherDecode "{\"description\":null,\"spentTime\":null}"
        `shouldBe` Right PatchExpenseRequest {date = Nothing, spentTime = Just Nothing, amount = Nothing, currency = Nothing, category = Nothing, description = Just Nothing}
      eitherDecode "{\"description\":\"Coffee\",\"spentTime\":\"09:30\",\"amount\":4.5}"
        `shouldBe` Right PatchExpenseRequest {date = Nothing, spentTime = Just (Just "09:30"), amount = Just 4.5, currency = Nothing, category = Nothing, description = Just (Just "Coffee")}

  describe "InvestorProfileDTO" $ do
    it "round-trips every ExperienceLevel, MarketDropReaction, and RiskTier via TextEnum and JSON" $ do
      mapM_
        ( \x -> do
            fromText (toText x) `shouldBe` Just (x :: ExperienceLevel)
            decode (encode x) `shouldBe` Just x
        )
        [minBound .. maxBound]
      mapM_
        ( \x -> do
            fromText (toText x) `shouldBe` Just (x :: MarketDropReaction)
            decode (encode x) `shouldBe` Just x
        )
        [minBound .. maxBound]
      mapM_
        ( \x -> do
            fromText (toText x) `shouldBe` Just (x :: RiskTier)
            decode (encode x) `shouldBe` Just x
        )
        [minBound .. maxBound]

    it "returns Nothing / parse error for unknown enum strings" $ do
      (fromText "expert" :: Maybe ExperienceLevel) `shouldBe` Nothing
      (fromText "panic" :: Maybe MarketDropReaction) `shouldBe` Nothing
      (fromText "ultra" :: Maybe RiskTier) `shouldBe` Nothing
      (eitherDecode "\"panic\"" :: Either String MarketDropReaction) `shouldSatisfy` isLeft

    it "parses AssessmentRequest from camelCase JSON" $ do
      let raw =
            "{\"capacity\":{\"timeHorizonYears\":10,\"emergencyFundMonths\":6,\"investableAmount\":25000,\"monthlyContribution\":500,\"currency\":\"USD\"},"
              <> "\"tolerance\":{\"experienceLevel\":\"intermediate\",\"maxAcceptableLossPct\":20,\"marketDropReaction\":\"hold\",\"esgPreference\":true}}"
      eitherDecode raw
        `shouldBe` Right
          AssessmentRequest
            { capacity = FinancialCapacity 10 6 25000 500 "USD",
              tolerance = RiskTolerance Intermediate 20 Hold True
            }

  describe "FxDTO & NetWorthDTO" $ do
    it "encodes FxRates and NetWorthSummary with expected JSON keys" $ do
      let fx = FxRates {base = "USD", asOf = day, source = "src", rates = Map.fromList [("USD", 1.0)]}
      toJSON fx
        `shouldBe` object
          [ "base" .= ("USD" :: String),
            "asOf" .= day,
            "source" .= ("src" :: String),
            "rates" .= object ["USD" .= (1.0 :: Double)]
          ]
      let nw =
            NetWorthSummary
              { currency = "USD",
                asOf = Nothing,
                totalAssets = 0,
                totalLiabilities = 0,
                netWorth = 0,
                assetCount = 0,
                liabilityCount = 0,
                byCategory = [],
                history = [],
                missingRates = [],
                fx = FxInfo day "src"
              }
      toJSON nw
        `shouldBe` object
          [ "currency" .= ("USD" :: String),
            "asOf" .= Null,
            "totalAssets" .= (0 :: Double),
            "totalLiabilities" .= (0 :: Double),
            "netWorth" .= (0 :: Double),
            "assetCount" .= (0 :: Int),
            "liabilityCount" .= (0 :: Int),
            "byCategory" .= ([] :: [Value]),
            "history" .= ([] :: [Value]),
            "missingRates" .= ([] :: [String]),
            "fx" .= object ["asOf" .= day, "source" .= ("src" :: String)]
          ]

  describe "NudgeDTO" $ do
    it "parses UpsertNudgeGoalRequest with optional fields omitted or provided" $ do
      eitherDecode "{\"goalName\":\"Trip\",\"targetAmount\":1000,\"currency\":\"USD\"}"
        `shouldBe` Right
          UpsertNudgeGoalRequest
            { goalName = "Trip",
              targetAmount = 1000,
              currentAmount = Nothing,
              currency = "USD",
              targetCategories = Nothing,
              notificationsEnabled = Nothing
            }
      eitherDecode
        "{\"goalName\":\"Trip\",\"targetAmount\":1000,\"currentAmount\":250,\"currency\":\"EUR\",\"targetCategories\":[\"dining\",\"shopping\"],\"notificationsEnabled\":false}"
        `shouldBe` Right
          UpsertNudgeGoalRequest
            { goalName = "Trip",
              targetAmount = 1000,
              currentAmount = Just 250,
              currency = "EUR",
              targetCategories = Just ["dining", "shopping"],
              notificationsEnabled = Just False
            }

    it "parses ResolveNudgeRequest with and without actualSaved" $ do
      eitherDecode "{\"outcome\":\"spent\"}"
        `shouldBe` Right ResolveNudgeRequest {outcome = "spent", actualSaved = Nothing}
      eitherDecode "{\"outcome\":\"avoided\",\"actualSaved\":35.5}"
        `shouldBe` Right ResolveNudgeRequest {outcome = "avoided", actualSaved = Just 35.5}
