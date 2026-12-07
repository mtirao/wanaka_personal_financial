-- | Handlers for stores, products, shopping lists, list items, completion
-- (auto-syncing a linked Expense), and cross-store price comparison.
module ShoppingController
  ( -- * Stores
    listStoresHandler,
    createStoreHandler,
    getStoreHandler,
    updateStoreHandler,
    patchStoreHandler,
    deleteStoreHandler,
    -- * Products
    listProductsHandler,
    createProductHandler,
    getProductHandler,
    updateProductHandler,
    patchProductHandler,
    deleteProductHandler,
    productPricesHandler,
    -- * Shopping lists
    listShoppingListsHandler,
    createShoppingListHandler,
    getShoppingListHandler,
    updateShoppingListHandler,
    patchShoppingListHandler,
    deleteShoppingListHandler,
    completeShoppingListHandler,
    reopenShoppingListHandler,
    -- * Shopping list items
    createShoppingItemHandler,
    updateShoppingItemHandler,
    patchShoppingItemHandler,
    deleteShoppingItemHandler,
    -- * Pure helpers (exported for unit tests)
    storeChecks,
    productChecks,
    shoppingListChecks,
    shoppingItemChecks,
    toStoreDTO,
    toProductDTO,
    expenseDescriptionForList,
  )
where

import Control.Monad (forM)
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int32)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Ratio (denominator)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, UTCTime, getCurrentTime, utctDay)
import Data.UUID (UUID)
import Data.UUID.V4 (nextRandom)
import Hasql.Pool (Pool, UsageError)
import Rel8 (Result)
import Servant

import ApiError (throwApiError)
import DbError (DbFailure (..), classifyDbError, dbFailure)
import DbRun (runDb, runDbUnique)
import ExpenseDTO (expenseCategories)
import Fx (ratesFor)
import InvestorProfileDTO (fromText, toText)
import ShoppingDTO
import ShoppingPricing (compareProductPrices, resolveItemPrices, round2Sci)
import ShoppingRepo
import Tables
import Validation

-- ------------------------------------------------------------------ Errors

storeNotFound :: Handler a
storeNotFound = throwApiError err404 "STORE_NOT_FOUND" "No store with this id."

productNotFound :: Handler a
productNotFound = throwApiError err404 "PRODUCT_NOT_FOUND" "No product with this id."

listNotFound :: Handler a
listNotFound = throwApiError err404 "SHOPPING_LIST_NOT_FOUND" "No shopping list with this id."

itemNotFound :: Handler a
itemNotFound = throwApiError err404 "SHOPPING_ITEM_NOT_FOUND" "No item with this id in this shopping list."

runDbFkConflict :: Text -> Text -> Text -> IO (Either UsageError a) -> Handler a
runDbFkConflict entity code msg io =
  liftIO io >>= \case
    Left e | classifyDbError e == ForeignKeyViolation -> throwApiError err409 code msg
    Left e -> dbFailure entity e
    Right a -> pure a

-- -------------------------------------------------------------------- DTOs

toStoreDTO :: Store Result -> StoreDTO
toStoreDTO s =
  StoreDTO
    { key = s.storeId,
      name = s.name,
      address = s.address,
      latitude = s.latitude,
      longitude = s.longitude,
      createdAt = s.createdAt,
      updatedAt = s.updatedAt
    }

toProductDTO :: Product Result -> ProductDTO
toProductDTO p =
  ProductDTO
    { key = p.productId,
      name = p.name,
      brand = p.brand,
      presentation = p.presentation,
      defaultUnit = fromMaybe UnitEach (fromText p.defaultUnit),
      createdAt = p.createdAt,
      updatedAt = p.updatedAt
    }

toItemDTO :: ProductDTO -> ShoppingListItem Result -> ShoppingListItemDTO
toItemDTO prod i =
  ShoppingListItemDTO
    { key = i.itemId,
      shoppingListId = i.shoppingListId,
      product = prod,
      unit = fromMaybe UnitEach (fromText i.unit),
      quantity = i.quantity,
      unitPrice = i.unitPrice,
      totalPrice = i.totalPrice,
      purchased = i.purchased,
      notes = i.notes,
      position = fromIntegral i.position,
      createdAt = i.createdAt,
      updatedAt = i.updatedAt
    }

itemEffectiveTotal :: ShoppingListItem Result -> Scientific
itemEffectiveTotal i =
  case i.totalPrice of
    Just t -> t
    Nothing -> case i.unitPrice of
      Just u -> round2Sci (u * i.quantity)
      Nothing -> 0

purchasedTotal :: [ShoppingListItem Result] -> Scientific
purchasedTotal items = round2Sci (sum [itemEffectiveTotal i | i <- items, i.purchased])

toListSummaryDTO :: StoreDTO -> ShoppingList Result -> [ShoppingListItem Result] -> ShoppingListSummaryDTO
toListSummaryDTO st l items =
  ShoppingListSummaryDTO
    { key = l.shoppingListId,
      store = st,
      title = l.title,
      shoppingDate = l.shoppingDate,
      currency = l.currency,
      category = l.category,
      status = fromMaybe ListOpen (fromText l.status),
      expenseId = l.expenseId,
      itemCount = length items,
      purchasedCount = length [() | i <- items, i.purchased],
      totalAmount = purchasedTotal items,
      createdAt = l.createdAt,
      updatedAt = l.updatedAt,
      completedAt = l.completedAt
    }

toListDetailDTO :: StoreDTO -> ShoppingList Result -> [ShoppingListItemDTO] -> [ShoppingListItem Result] -> ShoppingListDetailDTO
toListDetailDTO st l itemDtos rawItems =
  ShoppingListDetailDTO
    { key = l.shoppingListId,
      store = st,
      title = l.title,
      shoppingDate = l.shoppingDate,
      currency = l.currency,
      category = l.category,
      status = fromMaybe ListOpen (fromText l.status),
      expenseId = l.expenseId,
      notes = l.notes,
      itemCount = length rawItems,
      purchasedCount = length [() | i <- rawItems, i.purchased],
      totalAmount = purchasedTotal rawItems,
      items = itemDtos,
      createdAt = l.createdAt,
      updatedAt = l.updatedAt,
      completedAt = l.completedAt
    }

expenseDescriptionForList :: Text -> Maybe Text -> Maybe Text
expenseDescriptionForList storeName mTitle =
  let raw = case normalizeOptional mTitle of
        Just t -> storeName <> " — " <> t
        Nothing -> storeName
   in Just (T.take 120 raw)

-- -------------------------------------------------------------- Validation

storeChecks :: StoreRequest -> [Check]
storeChecks req =
  [ requireText "name" 80 req.name,
    optionalText "address" 300 req.address,
    check (isJust req.latitude == isJust req.longitude) "latitude" "Provide both latitude and longitude, or neither",
    check (maybe True (\lat -> lat >= -90 && lat <= 90) req.latitude) "latitude" "Must be between -90 and 90",
    check (maybe True (\lon -> lon >= -180 && lon <= 180) req.longitude) "longitude" "Must be between -180 and 180"
  ]

productChecks :: ProductRequest -> [Check]
productChecks req =
  [ requireText "name" 120 req.name,
    optionalText "brand" 80 req.brand,
    optionalText "presentation" 80 req.presentation
  ]

shoppingListChecks :: Maybe Text -> Text -> Text -> Maybe Text -> [Check]
shoppingListChecks mTitle currency category mNotes =
  [ optionalText "title" 120 mTitle,
    currencyCode currency,
    oneOf "category" expenseCategories category,
    optionalText "notes" 500 mNotes
  ]

shoppingItemChecks :: Scientific -> Maybe Scientific -> Maybe Scientific -> Maybe Text -> [Check]
shoppingItemChecks qty mUnit mTotal mNotes =
  [ check (qty > 0 && qty <= 1e8) "quantity" "Must be more than 0 and at most 100,000,000",
    check (denominator (toRational qty * 1000) == 1) "quantity" "Use at most 3 decimal places",
    optionalMoney "unitPrice" mUnit,
    optionalDecimals4 "unitPrice" mUnit,
    optionalMoney "totalPrice" mTotal,
    optionalDecimals2 "totalPrice" mTotal,
    optionalText "notes" 200 mNotes
  ]
  where
    optionalMoney f = maybe Nothing (\v -> check (v >= 0 && v <= 1e12) f "Must be between 0 and 1,000,000,000,000")
    optionalDecimals4 f = maybe Nothing (\v -> check (denominator (toRational v * 10000) == 1) f "Use at most 4 decimal places")
    optionalDecimals2 f = maybe Nothing (\v -> check (denominator (toRational v * 100) == 1) f "Use at most 2 decimal places")

-- ------------------------------------------------------------------ Stores

requireStore :: Pool -> Text -> UUID -> Handler (Store Result)
requireStore pool owner sid =
  runDb "STORE" (findStore owner sid pool) >>= \case
    [] -> storeNotFound
    (s : _) -> pure s

listStoresHandler :: Pool -> Text -> Handler [StoreDTO]
listStoresHandler pool owner =
  map toStoreDTO <$> runDb "STORE" (listStores owner pool)

createStoreHandler :: Pool -> Text -> StoreRequest -> Handler StoreDTO
createStoreHandler pool owner req = do
  runChecks (storeChecks req)
  stamp <- liftIO getCurrentTime
  sid <- liftIO nextRandom
  let row =
        Store
          { storeId = sid,
            userId = owner,
            name = T.strip req.name,
            address = normalizeOptional req.address,
            latitude = req.latitude,
            longitude = req.longitude,
            createdAt = stamp,
            updatedAt = stamp
          }
  runDb "STORE" (insertStore row pool) >>= \case
    (s : _) -> pure (toStoreDTO s)
    [] -> pure (toStoreDTO row)

getStoreHandler :: Pool -> Text -> UUID -> Handler StoreDTO
getStoreHandler pool owner sid = toStoreDTO <$> requireStore pool owner sid

updateStoreHandler :: Pool -> Text -> UUID -> StoreRequest -> Handler StoreDTO
updateStoreHandler pool owner sid req = do
  _ <- requireStore pool owner sid
  runChecks (storeChecks req)
  stamp <- liftIO getCurrentTime
  runDb "STORE" (updateStore owner sid (T.strip req.name) (normalizeOptional req.address) req.latitude req.longitude stamp pool) >>= \case
    [] -> storeNotFound
    (s : _) -> pure (toStoreDTO s)

patchStoreHandler :: Pool -> Text -> UUID -> PatchStoreRequest -> Handler StoreDTO
patchStoreHandler pool owner sid patch = do
  existing <- requireStore pool owner sid
  updateStoreHandler
    pool
    owner
    sid
    StoreRequest
      { name = fromMaybe existing.name patch.name,
        address = fromMaybe existing.address patch.address,
        latitude = fromMaybe existing.latitude patch.latitude,
        longitude = fromMaybe existing.longitude patch.longitude
      }

deleteStoreHandler :: Pool -> Text -> UUID -> Handler NoContent
deleteStoreHandler pool owner sid =
  runDbFkConflict "STORE" "STORE_IN_USE" "This store is used by one or more shopping lists." (deleteStore owner sid pool) >>= \case
    [] -> storeNotFound
    _ -> pure NoContent

-- ---------------------------------------------------------------- Products

requireProduct :: Pool -> Text -> UUID -> Handler (Product Result)
requireProduct pool owner pid =
  runDb "PRODUCT" (findProduct owner pid pool) >>= \case
    [] -> productNotFound
    (p : _) -> pure p

listProductsHandler :: Pool -> Text -> Maybe Text -> Handler [ProductDTO]
listProductsHandler pool owner mQuery = do
  rows <- runDb "PRODUCT" (listProducts owner pool)
  let q = T.toLower (T.strip (fromMaybe "" mQuery))
      matches :: Product Result -> Bool
      matches p =
        T.null q
          || T.isInfixOf q (T.toLower p.name)
          || maybe False (T.isInfixOf q . T.toLower) p.brand
          || maybe False (T.isInfixOf q . T.toLower) p.presentation
  pure [toProductDTO p | p <- rows, matches p]

createProductHandler :: Pool -> Text -> ProductRequest -> Handler ProductDTO
createProductHandler pool owner req = do
  runChecks (productChecks req)
  stamp <- liftIO getCurrentTime
  pid <- liftIO nextRandom
  let row =
        Product
          { productId = pid,
            userId = owner,
            name = T.strip req.name,
            brand = normalizeOptional req.brand,
            presentation = normalizeOptional req.presentation,
            defaultUnit = toText req.defaultUnit,
            createdAt = stamp,
            updatedAt = stamp
          }
  runDbUnique "PRODUCT" "PRODUCT_ALREADY_EXISTS" "A product with the same name, brand, and presentation already exists." (insertProduct row pool) >>= \case
    (p : _) -> pure (toProductDTO p)
    [] -> pure (toProductDTO row)

getProductHandler :: Pool -> Text -> UUID -> Handler ProductDTO
getProductHandler pool owner pid = toProductDTO <$> requireProduct pool owner pid

updateProductHandler :: Pool -> Text -> UUID -> ProductRequest -> Handler ProductDTO
updateProductHandler pool owner pid req = do
  _ <- requireProduct pool owner pid
  runChecks (productChecks req)
  stamp <- liftIO getCurrentTime
  runDbUnique
    "PRODUCT"
    "PRODUCT_ALREADY_EXISTS"
    "A product with the same name, brand, and presentation already exists."
    (updateProduct owner pid (T.strip req.name) (normalizeOptional req.brand) (normalizeOptional req.presentation) (toText req.defaultUnit) stamp pool)
    >>= \case
      [] -> productNotFound
      (p : _) -> pure (toProductDTO p)

patchProductHandler :: Pool -> Text -> UUID -> PatchProductRequest -> Handler ProductDTO
patchProductHandler pool owner pid patch = do
  existing <- requireProduct pool owner pid
  let existingUnit = fromMaybe UnitEach (fromText existing.defaultUnit)
  updateProductHandler
    pool
    owner
    pid
    ProductRequest
      { name = fromMaybe existing.name patch.name,
        brand = fromMaybe existing.brand patch.brand,
        presentation = fromMaybe existing.presentation patch.presentation,
        defaultUnit = fromMaybe existingUnit patch.defaultUnit
      }

deleteProductHandler :: Pool -> Text -> UUID -> Handler NoContent
deleteProductHandler pool owner pid =
  runDbFkConflict "PRODUCT" "PRODUCT_IN_USE" "This product is used in one or more shopping lists." (deleteProduct owner pid pool) >>= \case
    [] -> productNotFound
    _ -> pure NoContent

productPricesHandler :: Pool -> Text -> UUID -> Maybe Text -> Handler ProductPriceComparisonDTO
productPricesHandler pool owner pid mCurrency = do
  prod <- toProductDTO <$> requireProduct pool owner pid
  let currency = fromMaybe "USD" mCurrency
  nowDay <- utctDay <$> liftIO getCurrentTime
  rows <- runDb "SHOPPING_ITEM" (listProductPriceHistory owner pid pool)
  pure (compareProductPrices currency (ratesFor currency nowDay) prod rows)

-- ---------------------------------------------------------- Shopping Lists

requireList :: Pool -> Text -> UUID -> Handler (ShoppingList Result)
requireList pool owner lid =
  runDb "SHOPPING_LIST" (findShoppingList owner lid pool) >>= \case
    [] -> listNotFound
    (l : _) -> pure l

loadListDetail :: Pool -> Text -> ShoppingList Result -> Handler ShoppingListDetailDTO
loadListDetail pool owner lst = do
  st <- toStoreDTO <$> requireStore pool owner lst.storeId
  rawItems <- runDb "SHOPPING_ITEM" (listItemsOfList lst.shoppingListId pool)
  prods <- runDb "PRODUCT" (listProducts owner pool)
  let prodMap = Map.fromList [(p.productId, toProductDTO p) | p <- prods]
      itemDtos = mapMaybe (\i -> (`toItemDTO` i) <$> Map.lookup i.productId prodMap) rawItems
  pure (toListDetailDTO st lst itemDtos rawItems)

listShoppingListsHandler ::
  Pool ->
  Text ->
  Maybe ShoppingListStatus ->
  Maybe UUID ->
  Maybe Day ->
  Maybe Day ->
  Handler [ShoppingListSummaryDTO]
listShoppingListsHandler pool owner mStatus mStoreId mFrom mTo = do
  lists <- runDb "SHOPPING_LIST" (listShoppingLists owner (toText <$> mStatus) mStoreId mFrom mTo pool)
  stores <- runDb "STORE" (listStores owner pool)
  allItems <- runDb "SHOPPING_ITEM" (listItemsOfUser owner pool)
  let storeMap = Map.fromList [(s.storeId, toStoreDTO s) | s <- stores]
      itemsByList = Map.fromListWith (flip (++)) [(i.shoppingListId, [i]) | i <- allItems]
  pure
    [ toListSummaryDTO st l (Map.findWithDefault [] l.shoppingListId itemsByList)
      | l <- lists,
        Just st <- [Map.lookup l.storeId storeMap]
    ]

createShoppingListHandler :: Pool -> Text -> CreateShoppingListRequest -> Handler ShoppingListDetailDTO
createShoppingListHandler pool owner req = do
  let cat = fromMaybe "groceries" req.category
  runChecks (shoppingListChecks req.title req.currency cat req.notes)
  st <- requireStore pool owner req.storeId
  prods <- runDb "PRODUCT" (listProducts owner pool)
  let prodMap = Map.fromList [(p.productId, p) | p <- prods]
      initReqs = fromMaybe [] req.items
  stamp <- liftIO getCurrentTime
  lid <- liftIO nextRandom
  itemRows <-
    forM (zip [0 :: Int32 ..] initReqs) $ \(pos, ir) -> do
      prod <- maybe productNotFound pure (Map.lookup ir.productId prodMap)
      runChecks (shoppingItemChecks ir.quantity ir.unitPrice ir.totalPrice ir.notes)
      iid <- liftIO nextRandom
      let chosenUnit = fromMaybe (fromMaybe UnitEach (fromText prod.defaultUnit)) ir.unit
          (up, tp) = resolveItemPrices ir.quantity ir.unitPrice ir.totalPrice
      pure
        ShoppingListItem
          { itemId = iid,
            shoppingListId = lid,
            productId = prod.productId,
            unit = toText chosenUnit,
            quantity = ir.quantity,
            unitPrice = up,
            totalPrice = tp,
            purchased = fromMaybe False ir.purchased,
            notes = normalizeOptional ir.notes,
            position = pos,
            createdAt = stamp,
            updatedAt = stamp
          }
  let lst =
        ShoppingList
          { shoppingListId = lid,
            userId = owner,
            storeId = st.storeId,
            title = normalizeOptional req.title,
            shoppingDate = req.shoppingDate,
            currency = req.currency,
            category = cat,
            status = toText ListOpen,
            expenseId = Nothing,
            notes = normalizeOptional req.notes,
            createdAt = stamp,
            updatedAt = stamp,
            completedAt = Nothing
          }
  runDb "SHOPPING_LIST" (insertShoppingListWithItems lst itemRows pool)
  let itemDtos = mapMaybe (\i -> (\p -> toItemDTO (toProductDTO p) i) <$> Map.lookup i.productId prodMap) itemRows
  pure (toListDetailDTO (toStoreDTO st) lst itemDtos itemRows)

getShoppingListHandler :: Pool -> Text -> UUID -> Handler ShoppingListDetailDTO
getShoppingListHandler pool owner lid = requireList pool owner lid >>= loadListDetail pool owner

updateShoppingListHandler :: Pool -> Text -> UUID -> UpdateShoppingListRequest -> Handler ShoppingListDetailDTO
updateShoppingListHandler pool owner lid req = do
  existing <- requireList pool owner lid
  st <- requireStore pool owner req.storeId
  nowDay <- today
  let extraChecks = [notFuture nowDay "shoppingDate" req.shoppingDate | existing.status == "completed"]
  runChecks (shoppingListChecks req.title req.currency req.category req.notes ++ extraChecks)
  stamp <- liftIO getCurrentTime
  updated <-
    runDb "SHOPPING_LIST" (updateShoppingList owner lid st.storeId (normalizeOptional req.title) req.shoppingDate req.currency req.category (normalizeOptional req.notes) stamp pool) >>= \case
      [] -> listNotFound
      (l : _) -> pure l
  syncExpenseIfCompleted pool owner updated st stamp
  loadListDetail pool owner updated

patchShoppingListHandler :: Pool -> Text -> UUID -> PatchShoppingListRequest -> Handler ShoppingListDetailDTO
patchShoppingListHandler pool owner lid patch = do
  existing <- requireList pool owner lid
  updateShoppingListHandler
    pool
    owner
    lid
    UpdateShoppingListRequest
      { storeId = fromMaybe existing.storeId patch.storeId,
        title = fromMaybe existing.title patch.title,
        shoppingDate = fromMaybe existing.shoppingDate patch.shoppingDate,
        currency = fromMaybe existing.currency patch.currency,
        category = fromMaybe existing.category patch.category,
        notes = fromMaybe existing.notes patch.notes
      }

deleteShoppingListHandler :: Pool -> Text -> UUID -> Maybe Bool -> Handler NoContent
deleteShoppingListHandler pool owner lid mDeleteExpense =
  runDb "SHOPPING_LIST" (deleteShoppingList owner lid (fromMaybe False mDeleteExpense) pool) >>= \case
    [] -> listNotFound
    _ -> pure NoContent

completeShoppingListHandler :: Pool -> Text -> UUID -> Handler ShoppingListDetailDTO
completeShoppingListHandler pool owner lid = do
  lst <- requireList pool owner lid
  st <- requireStore pool owner lst.storeId
  items <- runDb "SHOPPING_ITEM" (listItemsOfList lid pool)
  nowDay <- today
  let total = purchasedTotal items
  runChecks
    [ notFuture nowDay "shoppingDate" lst.shoppingDate,
      check (total > 0 && total <= 1e12) "items" "Mark at least one item as purchased with a positive price before completing"
    ]
  stamp <- liftIO getCurrentTime
  (eid, updating) <- case lst.expenseId of
    Just existingEid -> pure (existingEid, True)
    Nothing -> (\newId -> (newId, False)) <$> liftIO nextRandom
  let expRow =
        Expense
          { expenseId = eid,
            userId = owner,
            date = lst.shoppingDate,
            spentTime = Nothing,
            amount = total,
            currency = lst.currency,
            category = lst.category,
            description = expenseDescriptionForList st.name lst.title,
            createdAt = stamp,
            updatedAt = stamp
          }
  updated <-
    runDb "SHOPPING_LIST" (completeShoppingListTx owner lid expRow updating stamp pool) >>= \case
      [] -> listNotFound
      (l : _) -> pure l
  loadListDetail pool owner updated

reopenShoppingListHandler :: Pool -> Text -> UUID -> Handler ShoppingListDetailDTO
reopenShoppingListHandler pool owner lid = do
  _ <- requireList pool owner lid
  stamp <- liftIO getCurrentTime
  updated <-
    runDb "SHOPPING_LIST" (reopenShoppingList owner lid stamp pool) >>= \case
      [] -> listNotFound
      (l : _) -> pure l
  loadListDetail pool owner updated

-- | Keeps the linked Expense synchronized when a completed shopping list is edited.
syncExpenseIfCompleted :: Pool -> Text -> ShoppingList Result -> Store Result -> UTCTime -> Handler ()
syncExpenseIfCompleted pool owner lst st stamp =
  case (lst.status, lst.expenseId) of
    ("completed", Just eid) -> do
      items <- runDb "SHOPPING_ITEM" (listItemsOfList lst.shoppingListId pool)
      let total = purchasedTotal items
      if total > 0 && total <= 1e12
        then do
          let expRow =
                Expense
                  { expenseId = eid,
                    userId = owner,
                    date = lst.shoppingDate,
                    spentTime = Nothing,
                    amount = total,
                    currency = lst.currency,
                    category = lst.category,
                    description = expenseDescriptionForList st.name lst.title,
                    createdAt = stamp,
                    updatedAt = stamp
                  }
          _ <- runDb "EXPENSE" (syncLinkedExpense owner expRow stamp pool)
          pure ()
        else pure ()
    _ -> pure ()

-- ---------------------------------------------------------- Shopping Items

createShoppingItemHandler :: Pool -> Text -> UUID -> CreateShoppingItemRequest -> Handler ShoppingListItemDTO
createShoppingItemHandler pool owner lid req = do
  lst <- requireList pool owner lid
  prod <- requireProduct pool owner req.productId
  runChecks (shoppingItemChecks req.quantity req.unitPrice req.totalPrice req.notes)
  pos <- runDb "SHOPPING_ITEM" (nextItemPosition lid pool)
  stamp <- liftIO getCurrentTime
  iid <- liftIO nextRandom
  let chosenUnit = fromMaybe (fromMaybe UnitEach (fromText prod.defaultUnit)) req.unit
      (up, tp) = resolveItemPrices req.quantity req.unitPrice req.totalPrice
      row =
        ShoppingListItem
          { itemId = iid,
            shoppingListId = lid,
            productId = prod.productId,
            unit = toText chosenUnit,
            quantity = req.quantity,
            unitPrice = up,
            totalPrice = tp,
            purchased = fromMaybe False req.purchased,
            notes = normalizeOptional req.notes,
            position = pos,
            createdAt = stamp,
            updatedAt = stamp
          }
  saved <-
    runDb "SHOPPING_ITEM" (insertItem row pool) >>= \case
      (i : _) -> pure i
      [] -> pure row
  st <- requireStore pool owner lst.storeId
  syncExpenseIfCompleted pool owner lst st stamp
  pure (toItemDTO (toProductDTO prod) saved)

updateShoppingItemHandler :: Pool -> Text -> UUID -> UUID -> UpdateShoppingItemRequest -> Handler ShoppingListItemDTO
updateShoppingItemHandler pool owner lid iid req = do
  lst <- requireList pool owner lid
  existing <-
    runDb "SHOPPING_ITEM" (findItem lid iid pool) >>= \case
      [] -> itemNotFound
      (i : _) -> pure i
  runChecks (shoppingItemChecks req.quantity req.unitPrice req.totalPrice req.notes)
  let (up, tp) = resolveItemPrices req.quantity req.unitPrice req.totalPrice
  stamp <- liftIO getCurrentTime
  saved <-
    runDb "SHOPPING_ITEM" (updateItem lid iid (toText req.unit) req.quantity up tp req.purchased (normalizeOptional req.notes) stamp pool) >>= \case
      [] -> itemNotFound
      (i : _) -> pure i
  prod <- requireProduct pool owner existing.productId
  st <- requireStore pool owner lst.storeId
  syncExpenseIfCompleted pool owner lst st stamp
  pure (toItemDTO (toProductDTO prod) saved)

patchShoppingItemHandler :: Pool -> Text -> UUID -> UUID -> PatchShoppingItemRequest -> Handler ShoppingListItemDTO
patchShoppingItemHandler pool owner lid iid patch = do
  _ <- requireList pool owner lid
  existing <-
    runDb "SHOPPING_ITEM" (findItem lid iid pool) >>= \case
      [] -> itemNotFound
      (i : _) -> pure i
  let existingUnit = fromMaybe UnitEach (fromText existing.unit)
      newQty = fromMaybe existing.quantity patch.quantity
      (mUnit, mTotal) = case (patch.unitPrice, patch.totalPrice) of
        (Just u, Nothing) -> (u, Nothing) -- recompute totalPrice from new unitPrice
        (Nothing, Just t) -> (Nothing, t) -- recompute unitPrice from new totalPrice
        (Just u, Just t) -> (u, t)
        (Nothing, Nothing) ->
          case (patch.quantity, existing.unitPrice) of
            (Just _, Just u) -> (Just u, Nothing) -- quantity changed: recompute totalPrice
            _ -> (existing.unitPrice, existing.totalPrice)
  updateShoppingItemHandler
    pool
    owner
    lid
    iid
    UpdateShoppingItemRequest
      { unit = fromMaybe existingUnit patch.unit,
        quantity = newQty,
        unitPrice = mUnit,
        totalPrice = mTotal,
        purchased = fromMaybe existing.purchased patch.purchased,
        notes = fromMaybe existing.notes patch.notes
      }

deleteShoppingItemHandler :: Pool -> Text -> UUID -> UUID -> Handler NoContent
deleteShoppingItemHandler pool owner lid iid = do
  lst <- requireList pool owner lid
  runDb "SHOPPING_ITEM" (deleteItem lid iid pool) >>= \case
    [] -> itemNotFound
    _ -> do
      st <- requireStore pool owner lst.storeId
      stamp <- liftIO getCurrentTime
      syncExpenseIfCompleted pool owner lst st stamp
      pure NoContent
