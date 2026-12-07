module ControllerSpec (spec) where

import Data.Maybe (catMaybes)
import qualified Data.Text as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import qualified Data.UUID as UUID
import Servant (runHandler)
import Test.Hspec

import AuthController (meHandler)
import AuthDTO (UserDTO (..), UserResponse (..))
import ExpenseController (expenseChecks, fromRequest, toExpenseDTO)
import ExpenseDTO
import FxDTO (FxRates (..))
import HoldingController
  ( createAssetChecks,
    moneyChecks,
    toAssetDTO,
    toValuationDTO,
    updateAssetChecks,
    valuationChecks,
  )
import HoldingDTO
import InvestorProfileController (assessmentChecks, toDTO, toRow)
import InvestorProfileDTO
import InvestorScoring (Evaluation (..), evaluate)
import NetWorthController (fxRatesHandler)
import qualified ProfileController as PC
import ProfileDTO (ProfileDTO (..))
import Session (CurrentUser (..))
import Tables (Asset (..), Expense (..), InvestorProfile (..), Profile (..), Valuation (..))

spec :: Spec
spec = describe "Controller pure logic" $ do
  let today = fromGregorian 2026 12 6
      t0 = UTCTime (fromGregorian 2026 1 1) 0
      t1 = UTCTime (fromGregorian 2026 1 2) 10
      t2 = UTCTime (fromGregorian 2026 1 2) 20
      aid = UUID.fromWords 0 0 0 1
      vid1 = UUID.fromWords 0 0 0 10
      vid2 = UUID.fromWords 0 0 0 11
      vid3 = UUID.fromWords 0 0 0 12

  describe "AuthController.meHandler" $ do
    it "returns UserResponse built from CurrentUser" $ do
      let cu = CurrentUser {userId = "u-42", username = "ada@example.com", tokenHash = "ignored"}
      res <- runHandler (meHandler cu)
      res `shouldBe` Right (UserResponse UserDTO {key = "u-42", username = "ada@example.com"})

  describe "NetWorthController.fxRatesHandler" $ do
    it "defaults base currency to USD when omitted and respects explicit base" $ do
      rDefault <- runHandler (fxRatesHandler Nothing)
      rEur <- runHandler (fxRatesHandler (Just "EUR"))
      fmap (.base) rDefault `shouldBe` Right "USD"
      fmap (.base) rEur `shouldBe` Right "EUR"

  describe "ProfileController" $ do
    let validProfile =
          ProfileDTO
            { firstName = "Ada",
              lastName = "Lovelace",
              email = "ada@example.com",
              cellPhone = "+1234",
              phone = "+5678",
              gender = "female",
              address = "1 Main St",
              city = "London"
            }

    it "accepts empty or <= 200-char fields and rejects fields > 200 chars" $ do
      catMaybes (PC.profileChecks validProfile) `shouldBe` []
      let emptyProfile = ProfileDTO "" "" "" "" "" "" "" ""
      catMaybes (PC.profileChecks emptyProfile) `shouldBe` []
      let longText = T.replicate 201 "a"
          badProfile =
            ProfileDTO
              { firstName = longText,
                lastName = validProfile.lastName,
                email = validProfile.email,
                cellPhone = validProfile.cellPhone,
                phone = validProfile.phone,
                gender = validProfile.gender,
                address = validProfile.address,
                city = longText
              }
      map fst (catMaybes (PC.profileChecks badProfile)) `shouldBe` ["firstname", "city"]

    it "round-trips ProfileDTO <-> Profile Result preserving every field" $ do
      let row = PC.fromDTO "user-1" validProfile
      row.userId `shouldBe` "user-1"
      PC.toDTO row `shouldBe` validProfile

  describe "HoldingController" $ do
    describe "moneyChecks" $ do
      it "accepts 0, 2-decimal values, and 1e15; rejects negative, >1e15, and >2 decimals" $ do
        catMaybes (moneyChecks "value" 0) `shouldBe` []
        catMaybes (moneyChecks "value" 123.45) `shouldBe` []
        catMaybes (moneyChecks "value" 1e15) `shouldBe` []
        map fst (catMaybes (moneyChecks "value" (-0.01))) `shouldBe` ["value"]
        map fst (catMaybes (moneyChecks "value" (1e15 + 1))) `shouldBe` ["value"]
        map fst (catMaybes (moneyChecks "value" 10.123)) `shouldBe` ["value"]

    describe "valuationChecks" $ do
      it "validates value, non-future date (1 day slack), and note <= 500 chars" $ do
        catMaybes (valuationChecks today 100 (fromGregorian 2026 12 7) (Just "ok")) `shouldBe` []
        let errs = catMaybes (valuationChecks today (-5) (fromGregorian 2026 12 8) (Just (T.replicate 501 "x")))
        map fst errs `shouldBe` ["value", "valuedAt", "note"]

    describe "createAssetChecks and updateAssetChecks" $ do
      let validCreate =
            CreateAssetRequest
              { kind = KindAsset,
                name = "Checking",
                category = "bank_account",
                currency = "USD",
                notes = Just "Main",
                value = 5000.25,
                valuedAt = today
              }

      it "accepts valid asset and liability creation requests" $ do
        catMaybes (createAssetChecks today validCreate) `shouldBe` []
        let validDebt = CreateAssetRequest KindLiability "Mortgage" "mortgage" "USD" (Just "Main") 5000.25 today
        catMaybes (createAssetChecks today validDebt) `shouldBe` []

      it "rejects category mismatched with kind (asset category on liability and vice versa)" $ do
        let debtWithAssetCat = CreateAssetRequest KindLiability "Loan" "cash" "USD" Nothing 5000.25 today
            assetWithDebtCat = CreateAssetRequest KindAsset "Checking" "mortgage" "USD" Nothing 5000.25 today
        map fst (catMaybes (createAssetChecks today debtWithAssetCat)) `shouldBe` ["category"]
        map fst (catMaybes (createAssetChecks today assetWithDebtCat)) `shouldBe` ["category"]

      it "validates name, category, and notes on updateAssetChecks" $ do
        catMaybes (updateAssetChecks KindLiability (UpdateAssetRequest "Home Loan" "mortgage" Nothing)) `shouldBe` []
        let errs = updateAssetChecks KindAsset (UpdateAssetRequest "   " "mortgage" (Just (T.replicate 501 "z")))
        map fst (catMaybes errs) `shouldBe` ["name", "category", "notes"]

    describe "toAssetDTO and toValuationDTO" $ do
      let asset =
            Asset
              { assetId = aid,
                userId = "u1",
                kind = "liability",
                name = "Mortgage",
                category = "mortgage",
                currency = "USD",
                notes = Just "30y fixed",
                createdAt = t0,
                updatedAt = t1
              }
          v1 = Valuation vid1 aid 200000 (fromGregorian 2026 1 1) Nothing t0
          v2 = Valuation vid2 aid 195000 (fromGregorian 2026 2 1) (Just "feb") t1
          v3 = Valuation vid3 aid 194000 (fromGregorian 2026 2 1) (Just "feb revised") t2

      it "picks latest valuedAt (breaking ties by createdAt) as currentValue and second as previousValue" $ do
        let dto = toAssetDTO asset [v1, v3, v2]
        dto.key `shouldBe` aid
        dto.kind `shouldBe` KindLiability
        dto.currentValue `shouldBe` 194000
        dto.currentValueDate `shouldBe` fromGregorian 2026 2 1
        dto.previousValue `shouldBe` Just 195000

      it "falls back gracefully when valuation list is empty or has a single item" $ do
        let dtoEmpty = toAssetDTO asset []
            dtoOne = toAssetDTO asset [v1]
        dtoEmpty.currentValue `shouldBe` 0
        dtoEmpty.currentValueDate `shouldBe` fromGregorian 2026 1 1
        dtoEmpty.previousValue `shouldBe` Nothing
        dtoOne.currentValue `shouldBe` 200000
        dtoOne.previousValue `shouldBe` Nothing

      it "maps Valuation Result to ValuationDTO" $ do
        toValuationDTO v2
          `shouldBe` ValuationDTO
            { key = vid2,
              assetId = aid,
              value = 195000,
              valuedAt = fromGregorian 2026 2 1,
              note = Just "feb",
              createdAt = t1
            }

  describe "ExpenseController" $ do
    let validExp =
          ExpenseRequest
            { date = today,
              spentTime = Just "20:15",
              amount = 42.50,
              currency = "USD",
              category = "groceries",
              description = Just "  Market run  "
            }

    it "accepts valid ExpenseRequest" $ do
      catMaybes (expenseChecks today validExp) `shouldBe` []

    it "rejects zero/negative/huge/3-decimal amounts, bad currency, bad category, future date, bad spentTime, long description" $ do
      map fst (catMaybes (expenseChecks today validExp {amount = 0})) `shouldBe` ["amount"]
      map fst (catMaybes (expenseChecks today validExp {amount = -1})) `shouldBe` ["amount"]
      map fst (catMaybes (expenseChecks today validExp {amount = 1e12 + 1})) `shouldBe` ["amount"]
      map fst (catMaybes (expenseChecks today validExp {amount = 1.234})) `shouldBe` ["amount"]
      map fst (catMaybes (expenseChecks today validExp {spentTime = Just "25:00"})) `shouldBe` ["spentTime"]
      let badAll =
            ExpenseRequest
              { date = fromGregorian 2026 12 8,
                spentTime = Just "bad",
                amount = 0,
                currency = "us",
                category = "yacht",
                description = Just (T.replicate 121 "d")
              }
      map fst (catMaybes (expenseChecks today badAll))
        `shouldBe` ["amount", "currency", "category", "date", "spentTime", "description"]

    it "normalizes blank/padded description in fromRequest and maps back with toExpenseDTO" $ do
      let row1 = fromRequest aid "u1" validExp t0 t1
          row2 = fromRequest aid "u1" validExp {description = Just "   "} t0 t1
      row1.description `shouldBe` Just "Market run"
      row2.description `shouldBe` Nothing
      let dto = toExpenseDTO row1
      dto.key `shouldBe` aid
      dto.description `shouldBe` Just "Market run"
      dto.amount `shouldBe` 42.50

  describe "InvestorProfileController" $ do
    let validReq =
          AssessmentRequest
            { capacity = FinancialCapacity 10 6 50000 1000 "USD",
              tolerance = RiskTolerance Intermediate 25 Hold True
            }

    it "accepts valid AssessmentRequest at boundaries" $ do
      catMaybes (assessmentChecks validReq) `shouldBe` []
      let minBounds =
            AssessmentRequest
              { capacity = FinancialCapacity 1 0 0.01 0 "EUR",
                tolerance = RiskTolerance Beginner 0 SellEverything False
              }
          maxBounds =
            AssessmentRequest
              { capacity = FinancialCapacity 60 120 1e15 1e15 "GBP",
                tolerance = RiskTolerance Advanced 100 BuyMore True
              }
      catMaybes (assessmentChecks minBounds) `shouldBe` []
      catMaybes (assessmentChecks maxBounds) `shouldBe` []

    it "reports qualified field keys (capacity.* / tolerance.*) on invalid inputs" $ do
      let bad =
            AssessmentRequest
              { capacity = FinancialCapacity 0 121 0 (-10) "usd",
                tolerance = RiskTolerance Beginner 101 Hold False
              }
          fields = map fst (catMaybes (assessmentChecks bad))
      fields `shouldContain` ["capacity.timeHorizonYears"]
      fields `shouldContain` ["capacity.emergencyFundMonths"]
      fields `shouldContain` ["capacity.investableAmount"]
      fields `shouldContain` ["capacity.monthlyContribution"]
      fields `shouldContain` ["capacity.currency"]
      fields `shouldContain` ["tolerance.maxAcceptableLossPct"]

    it "rejects amounts with more than 2 decimal places" $ do
      let badDecimals =
            AssessmentRequest
              { capacity = FinancialCapacity 10 6 100.123 50.005 "USD",
                tolerance = validReq.tolerance
              }
          fields = map fst (catMaybes (assessmentChecks badDecimals))
      fields `shouldBe` ["capacity.investableAmount", "capacity.monthlyContribution"]

    it "round-trips toRow -> toDTO with accurate reviewDueAt and reviewRequired" $ do
      let created = UTCTime (fromGregorian 2025 1 15) 0
          updated = UTCTime (fromGregorian 2025 6 1) 43200
          due = UTCTime (fromGregorian 2026 6 1) 43200
          ev = evaluate validReq.capacity validReq.tolerance
          row = toRow "u1" validReq ev created updated
      case toDTO (addUTCTime (-1) due) row of
        Nothing -> expectationFailure "expected Just InvestorProfileDTO"
        Just dto -> do
          dto.capacity `shouldBe` validReq.capacity
          dto.tolerance `shouldBe` validReq.tolerance
          dto.riskScore `shouldBe` ev.riskScore
          dto.riskTier `shouldBe` ev.riskTier
          dto.targetAllocation `shouldBe` ev.targetAllocation
          dto.createdAt `shouldBe` created
          dto.updatedAt `shouldBe` updated
          dto.reviewDueAt `shouldBe` due
          dto.reviewRequired `shouldBe` False

      case toDTO due row of
        Nothing -> expectationFailure "expected Just InvestorProfileDTO"
        Just dtoExpired -> dtoExpired.reviewRequired `shouldBe` True

    it "returns Nothing from toDTO when a stored enum string is corrupt" $ do
      let ev = evaluate validReq.capacity validReq.tolerance
          row = toRow "u1" validReq ev t0 t0
          corruptRow lvl react tier =
            InvestorProfile
              { userId = row.userId,
                timeHorizonYears = row.timeHorizonYears,
                emergencyFundMonths = row.emergencyFundMonths,
                investableAmount = row.investableAmount,
                monthlyContribution = row.monthlyContribution,
                currency = row.currency,
                experienceLevel = lvl,
                maxAcceptableLossPct = row.maxAcceptableLossPct,
                marketDropReaction = react,
                esgPreference = row.esgPreference,
                capacityScore = row.capacityScore,
                toleranceScore = row.toleranceScore,
                riskScore = row.riskScore,
                riskTier = tier,
                equitiesPct = row.equitiesPct,
                fixedIncomePct = row.fixedIncomePct,
                alternativesPct = row.alternativesPct,
                cashPct = row.cashPct,
                createdAt = row.createdAt,
                updatedAt = row.updatedAt
              }
      toDTO t0 (corruptRow row.experienceLevel row.marketDropReaction "corrupt_tier") `shouldBe` Nothing
      toDTO t0 (corruptRow "corrupt_level" row.marketDropReaction row.riskTier) `shouldBe` Nothing
      toDTO t0 (corruptRow row.experienceLevel "corrupt_reaction" row.riskTier) `shouldBe` Nothing
