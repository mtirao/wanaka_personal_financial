{-# LANGUAGE ScopedTypeVariables #-}

module PasswordSpec (spec) where

import qualified Crypto.KDF.BCrypt as BCrypt
import Data.ByteString (ByteString)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Test.Hspec

import Password (burnVerification, hashPassword, verifyPassword)

spec :: Spec
spec = describe "Password" $ do
  describe "hashPassword and verifyPassword" $ do
    it "hashes with bcrypt cost 12 and verifies matching and non-matching passwords" $ do
      h <- hashPassword "correct-horse-battery-staple"
      T.isPrefixOf "$2b$12$" h `shouldBe` True
      verifyPassword "correct-horse-battery-staple" h `shouldBe` True
      verifyPassword "wrong-password" h `shouldBe` False
      verifyPassword "" h `shouldBe` False

    it "uses a distinct salt on every call and supports UTF-8 passwords" $ do
      h1 <- hashPassword "contraseña-🔐-2026"
      h2 <- hashPassword "contraseña-🔐-2026"
      h1 `shouldNotBe` h2
      verifyPassword "contraseña-🔐-2026" h1 `shouldBe` True
      verifyPassword "contraseña-🔐-2026" h2 `shouldBe` True

    it "verifies pgcrypto-style $2a$ hashes as well as $2b$" $ do
      raw :: ByteString <- BCrypt.hashPassword 4 (encodeUtf8 "legacy-pass")
      let hash2b = decodeUtf8 raw
          hash2a = "$2a$" <> T.drop 4 hash2b
      T.isPrefixOf "$2a$" hash2a `shouldBe` True
      verifyPassword "legacy-pass" hash2a `shouldBe` True
      verifyPassword "other-pass" hash2a `shouldBe` False

    it "returns False for empty or malformed hashes" $ do
      verifyPassword "anything" "" `shouldBe` False
      verifyPassword "anything" "not-a-bcrypt-hash" `shouldBe` False
      verifyPassword "anything" "$2b$12$short" `shouldBe` False

  describe "burnVerification" $ do
    it "always returns False for arbitrary inputs" $ do
      burnVerification "password123" `shouldBe` False
      burnVerification "" `shouldBe` False
