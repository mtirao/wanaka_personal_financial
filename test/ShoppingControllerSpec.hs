module ShoppingControllerSpec (spec) where

import Data.Maybe (catMaybes)
import qualified Data.Text as T
import Test.Hspec

import ShoppingController
  ( expenseDescriptionForList,
    productChecks,
    shoppingItemChecks,
    shoppingListChecks,
    storeChecks,
  )
import ShoppingDTO

spec :: Spec
spec = describe "ShoppingController pure logic" $ do
  describe "storeChecks" $ do
    it "accepts manual address without coordinates and address with valid coordinates" $ do
      catMaybes (storeChecks (StoreRequest "Walmart" (Just "123 Main St") Nothing Nothing)) `shouldBe` []
      catMaybes (storeChecks (StoreRequest "Walmart" Nothing (Just 37.7749) (Just (-122.4194)))) `shouldBe` []

    it "rejects blank name, long address, half-provided coordinates, and out-of-range coordinates" $ do
      map fst (catMaybes (storeChecks (StoreRequest "   " (Just (T.replicate 301 "a")) (Just 40.0) Nothing)))
        `shouldBe` ["name", "address", "latitude"]
      map fst (catMaybes (storeChecks (StoreRequest "Shop" Nothing (Just 91.0) (Just (-181.0)))))
        `shouldBe` ["latitude", "longitude"]

  describe "productChecks" $ do
    it "accepts valid products and rejects blank name or overlong brand/presentation" $ do
      catMaybes (productChecks (ProductRequest "Whole Milk" (Just "Kirkland") (Just "1L carton") UnitEach)) `shouldBe` []
      map fst (catMaybes (productChecks (ProductRequest "" (Just (T.replicate 81 "b")) (Just (T.replicate 81 "p")) UnitKg)))
        `shouldBe` ["name", "brand", "presentation"]

  describe "shoppingListChecks" $ do
    it "accepts valid list fields and rejects bad currency, category, title, and notes" $ do
      catMaybes (shoppingListChecks (Just "Weekly run") "USD" "groceries" Nothing) `shouldBe` []
      map fst (catMaybes (shoppingListChecks (Just (T.replicate 121 "t")) "usd" "invalid_cat" (Just (T.replicate 501 "n"))))
        `shouldBe` ["title", "currency", "category", "notes"]

  describe "shoppingItemChecks" $ do
    it "accepts 3-decimal quantities (weight) and 2-decimal prices, rejecting invalid values" $ do
      catMaybes (shoppingItemChecks 0.375 (Just 8.99) (Just 3.37) (Just "ripe")) `shouldBe` []
      map fst (catMaybes (shoppingItemChecks 0 (Just (-1)) (Just 1.234) (Just (T.replicate 201 "x"))))
        `shouldBe` ["quantity", "unitPrice", "totalPrice", "notes"]
      map fst (catMaybes (shoppingItemChecks 1.2345 Nothing Nothing Nothing))
        `shouldBe` ["quantity"]

  describe "expenseDescriptionForList" $ do
    it "combines store name and optional title, trimming blank title and capping at 120 chars" $ do
      expenseDescriptionForList "Walmart" Nothing `shouldBe` Just "Walmart"
      expenseDescriptionForList "Walmart" (Just "   ") `shouldBe` Just "Walmart"
      expenseDescriptionForList "Walmart" (Just "Weekly groceries") `shouldBe` Just "Walmart — Weekly groceries"
      fmap T.length (expenseDescriptionForList "Store" (Just (T.replicate 200 "a"))) `shouldBe` Just 120
