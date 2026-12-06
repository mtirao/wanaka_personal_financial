module ValidationSpec (spec) where

import Data.Aeson (Value, decode, object, (.=))
import Data.Time (fromGregorian)
import Network.HTTP.Types (hContentType)
import Servant (ServerError (..), runHandler)
import Test.Hspec

import Validation

spec :: Spec
spec = describe "Validation" $ do
  describe "check" $ do
    it "returns Nothing when True and Just (field, message) when False" $ do
      check True "name" "bad" `shouldBe` Nothing
      check False "name" "bad" `shouldBe` Just ("name", "bad")

  describe "requireText" $ do
    it "accepts non-empty text within maxLen (measuring stripped length)" $ do
      requireText "name" 5 "hello" `shouldBe` Nothing
      requireText "name" 5 "  hello  " `shouldBe` Nothing
      requireText "name" 5 "a" `shouldBe` Nothing

    it "rejects empty, whitespace-only, and over-length text" $ do
      requireText "name" 5 "" `shouldBe` Just ("name", "Must be 1 to 5 characters")
      requireText "name" 5 "   \t\n " `shouldBe` Just ("name", "Must be 1 to 5 characters")
      requireText "name" 5 "abcdef" `shouldBe` Just ("name", "Must be 1 to 5 characters")

  describe "optionalText" $ do
    it "accepts Nothing, empty string, and stripped text up to maxLen" $ do
      optionalText "notes" 5 Nothing `shouldBe` Nothing
      optionalText "notes" 5 (Just "") `shouldBe` Nothing
      optionalText "notes" 5 (Just "  12345  ") `shouldBe` Nothing

    it "rejects text whose stripped length exceeds maxLen" $ do
      optionalText "notes" 5 (Just "123456") `shouldBe` Just ("notes", "Must be at most 5 characters")

  describe "currencyCode and currencyCodeField" $ do
    it "accepts valid 3-letter uppercase ASCII codes" $ do
      currencyCode "USD" `shouldBe` Nothing
      currencyCode "EUR" `shouldBe` Nothing
      currencyCodeField "baseCurrency" "ARS" `shouldBe` Nothing

    it "rejects lowercase, wrong length, digits, and non-ASCII letters" $ do
      let expected f = Just (f, "Must be a 3-letter uppercase currency code (e.g. USD)")
      currencyCode "usd" `shouldBe` expected "currency"
      currencyCode "Usd" `shouldBe` expected "currency"
      currencyCode "US" `shouldBe` expected "currency"
      currencyCode "USDD" `shouldBe` expected "currency"
      currencyCode "US1" `shouldBe` expected "currency"
      currencyCode "ÜSD" `shouldBe` expected "currency"
      currencyCodeField "capacity.currency" "eur" `shouldBe` expected "capacity.currency"

  describe "oneOf" $ do
    it "accepts values in the allowed list and rejects others" $ do
      oneOf "category" ["cash", "equity"] "cash" `shouldBe` Nothing
      oneOf "category" ["cash", "equity"] "crypto"
        `shouldBe` Just ("category", "Must be one of: cash, equity")
      oneOf "category" [] "cash" `shouldBe` Just ("category", "Must be one of: ")

  describe "notFuture" $ do
    let now = fromGregorian 2026 12 6

    it "accepts past dates, today, and tomorrow (1-day timezone slack)" $ do
      notFuture now "date" (fromGregorian 2020 1 1) `shouldBe` Nothing
      notFuture now "date" (fromGregorian 2026 12 6) `shouldBe` Nothing
      notFuture now "date" (fromGregorian 2026 12 7) `shouldBe` Nothing

    it "rejects dates more than 1 day after today" $ do
      notFuture now "date" (fromGregorian 2026 12 8) `shouldBe` Just ("date", "Can't be in the future")

  describe "normalizeOptional" $ do
    it "turns Nothing and blank text into Nothing and trims non-blank text" $ do
      normalizeOptional Nothing `shouldBe` Nothing
      normalizeOptional (Just "") `shouldBe` Nothing
      normalizeOptional (Just "  \t\n  ") `shouldBe` Nothing
      normalizeOptional (Just "  note text  ") `shouldBe` Just "note text"

  describe "runChecks" $ do
    it "succeeds when all checks pass" $ do
      res <- runHandler (runChecks [Nothing, Nothing])
      res `shouldBe` Right ()

    it "throws 422 VALIDATION_FAILED with per-field messages in errorDetails.fields" $ do
      res <- runHandler (runChecks [Nothing, Just ("name", "Too short"), Just ("currency", "Bad code")])
      case res of
        Right () -> expectationFailure "expected 422 ServerError"
        Left err -> do
          errHTTPCode err `shouldBe` 422
          lookup hContentType (errHeaders err) `shouldBe` Just "application/json;charset=utf-8"
          decode (errBody err)
            `shouldBe` Just
              ( object
                  [ "errorCode" .= ("VALIDATION_FAILED" :: String),
                    "errorMessage" .= ("Some fields are invalid." :: String),
                    "errorDetails"
                      .= object
                        [ "fields"
                            .= object
                              [ "name" .= ("Too short" :: String),
                                "currency" .= ("Bad code" :: String)
                              ]
                        ]
                  ] ::
                  Value
              )
