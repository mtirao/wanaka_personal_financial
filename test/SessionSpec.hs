module SessionSpec (spec) where

import Data.Char (isAlphaNum, isHexDigit, isLower)
import qualified Data.Text as T
import Test.Hspec
import Web.Cookie

import Session

spec :: Spec
spec = describe "Session" $ do
  let cfgInsecure = SessionConfig {ttl = 3600, rememberTtl = 30 * 86400, secureCookie = False}
      cfgSecure = SessionConfig {ttl = 3600, rememberTtl = 30 * 86400, secureCookie = True}

  describe "cookieName" $ do
    it "is wanaka_session" $ do
      cookieName `shouldBe` "wanaka_session"

  describe "hashToken" $ do
    it "matches standard SHA-256 hex test vectors" $ do
      hashToken "" `shouldBe` "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
      hashToken "abc" `shouldBe` "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"

    it "produces a 64-character lowercase hex digest and distinguishes inputs" $ do
      let h1 = hashToken "token-one"
          h2 = hashToken "token-two"
      T.length h1 `shouldBe` 64
      T.all (\c -> isHexDigit c && (not (isAlphaNum c) || isLower c || c `elem` ['0' .. '9'])) h1 `shouldBe` True
      h1 `shouldNotBe` h2

  describe "newSessionToken" $ do
    it "generates a 43-char unpadded base64url token paired with its SHA-256 hash" $ do
      (t1, h1) <- newSessionToken
      (t2, h2) <- newSessionToken
      T.length t1 `shouldBe` 43
      T.all (\c -> isAlphaNum c || c == '-' || c == '_') t1 `shouldBe` True
      h1 `shouldBe` hashToken t1
      h2 `shouldBe` hashToken t2
      t1 `shouldNotBe` t2
      h1 `shouldNotBe` h2

  describe "tokenFromCookies" $ do
    it "extracts the token when wanaka_session is the only cookie" $ do
      tokenFromCookies "wanaka_session=abc123" `shouldBe` Just "abc123"

    it "extracts the token from among multiple cookies" $ do
      tokenFromCookies "theme=dark; wanaka_session=tok_xyz-99; lang=en" `shouldBe` Just "tok_xyz-99"

    it "returns Nothing when missing, empty header, or empty value" $ do
      tokenFromCookies "" `shouldBe` Nothing
      tokenFromCookies "other=value" `shouldBe` Nothing
      tokenFromCookies "wanaka_session=" `shouldBe` Nothing
      tokenFromCookies "my_wanaka_session=abc" `shouldBe` Nothing

  describe "sessionCookie" $ do
    it "builds a browser-session cookie (no Max-Age) when rememberMe is False" $ do
      let c = sessionCookie cfgInsecure False "tok123"
      setCookieName c `shouldBe` "wanaka_session"
      setCookieValue c `shouldBe` "tok123"
      setCookiePath c `shouldBe` Just "/"
      setCookieHttpOnly c `shouldBe` True
      setCookieSameSite c `shouldBe` Just sameSiteLax
      setCookieSecure c `shouldBe` False
      setCookieMaxAge c `shouldBe` Nothing

    it "builds a persistent cookie with Max-Age = rememberTtl when rememberMe is True" $ do
      let c = sessionCookie cfgSecure True "tok123"
      setCookieName c `shouldBe` "wanaka_session"
      setCookieValue c `shouldBe` "tok123"
      setCookiePath c `shouldBe` Just "/"
      setCookieHttpOnly c `shouldBe` True
      setCookieSameSite c `shouldBe` Just sameSiteLax
      setCookieSecure c `shouldBe` True
      setCookieMaxAge c `shouldBe` Just (realToFrac cfgSecure.rememberTtl)

  describe "expiredCookie" $ do
    it "clears the cookie value with Max-Age=0 and preserves security attributes" $ do
      let c1 = expiredCookie cfgInsecure
          c2 = expiredCookie cfgSecure
      setCookieName c1 `shouldBe` "wanaka_session"
      setCookieValue c1 `shouldBe` ""
      setCookiePath c1 `shouldBe` Just "/"
      setCookieHttpOnly c1 `shouldBe` True
      setCookieSameSite c1 `shouldBe` Just sameSiteLax
      setCookieMaxAge c1 `shouldBe` Just 0
      setCookieSecure c1 `shouldBe` False
      setCookieSecure c2 `shouldBe` True
