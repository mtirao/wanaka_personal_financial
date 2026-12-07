-- | Queries for stores, products, shopping lists, shopping list items, and
-- atomic completion/expense-sync transactions. Every query is scoped to owner.
module ShoppingRepo
  ( -- * Stores
    listStores,
    findStore,
    insertStore,
    updateStore,
    deleteStore,
    -- * Products
    listProducts,
    findProduct,
    insertProduct,
    updateProduct,
    deleteProduct,
    listProductPriceHistory,
    -- * Shopping lists
    listShoppingLists,
    findShoppingList,
    insertShoppingListWithItems,
    updateShoppingList,
    deleteShoppingList,
    completeShoppingListTx,
    reopenShoppingList,
    syncLinkedExpense,
    -- * Shopping list items
    listItemsOfList,
    listItemsOfUser,
    findItem,
    nextItemPosition,
    insertItem,
    updateItem,
    deleteItem,
  )
where

import Data.Functor.Contravariant ((>$<))
import Data.Int (Int32)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (Day, UTCTime)
import Data.UUID (UUID)
import Hasql.Pool (Pool, UsageError, use)
import Hasql.Session (statement)
import qualified Hasql.Transaction as Tx
import qualified Hasql.Transaction.Sessions as TxS
import Rel8
import Prelude hiding (filter, null)

import Tables

-- ------------------------------------------------------------------ Stores

listStores :: Text -> Pool -> IO (Either UsageError [Store Result])
listStores owner pool =
  use pool . statement () . run . select . orderBy ((.name) >$< asc) $ do
    s <- each storeSchema
    where_ (s.userId ==. lit owner)
    pure s

findStore :: Text -> UUID -> Pool -> IO (Either UsageError [Store Result])
findStore owner sid pool =
  use pool . statement () . run . select $ do
    s <- each storeSchema
    where_ (s.userId ==. lit owner &&. s.storeId ==. lit sid)
    pure s

insertStore :: Store Result -> Pool -> IO (Either UsageError [Store Result])
insertStore row pool =
  use pool . statement () . run $
    insert Insert {into = storeSchema, rows = values [lit row], onConflict = Abort, returning = Returning id}

updateStore ::
  Text ->
  UUID ->
  Text ->
  Maybe Text ->
  Maybe Double ->
  Maybe Double ->
  UTCTime ->
  Pool ->
  IO (Either UsageError [Store Result])
updateStore owner sid newName newAddr newLat newLon now pool =
  use pool . statement () . run $
    update
      Update
        { target = storeSchema,
          from = pure (),
          set = \_ row ->
            Store
              { storeId = row.storeId,
                userId = row.userId,
                name = lit newName,
                address = lit newAddr,
                latitude = lit newLat,
                longitude = lit newLon,
                createdAt = row.createdAt,
                updatedAt = lit now
              },
          updateWhere = \_ row -> row.userId ==. lit owner &&. row.storeId ==. lit sid,
          returning = Returning id
        }

deleteStore :: Text -> UUID -> Pool -> IO (Either UsageError [UUID])
deleteStore owner sid pool =
  use pool . statement () . run $
    delete
      Delete
        { from = storeSchema,
          using = pure (),
          deleteWhere = \_ row -> row.userId ==. lit owner &&. row.storeId ==. lit sid,
          returning = Returning (.storeId)
        }

-- ---------------------------------------------------------------- Products

listProducts :: Text -> Pool -> IO (Either UsageError [Product Result])
listProducts owner pool =
  use pool . statement () . run . select . orderBy ((.name) >$< asc) $ do
    p <- each productSchema
    where_ (p.userId ==. lit owner)
    pure p

findProduct :: Text -> UUID -> Pool -> IO (Either UsageError [Product Result])
findProduct owner pid pool =
  use pool . statement () . run . select $ do
    p <- each productSchema
    where_ (p.userId ==. lit owner &&. p.productId ==. lit pid)
    pure p

insertProduct :: Product Result -> Pool -> IO (Either UsageError [Product Result])
insertProduct row pool =
  use pool . statement () . run $
    insert Insert {into = productSchema, rows = values [lit row], onConflict = Abort, returning = Returning id}

updateProduct ::
  Text ->
  UUID ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Text ->
  UTCTime ->
  Pool ->
  IO (Either UsageError [Product Result])
updateProduct owner pid newName newBrand newPres newUnit now pool =
  use pool . statement () . run $
    update
      Update
        { target = productSchema,
          from = pure (),
          set = \_ row ->
            Product
              { productId = row.productId,
                userId = row.userId,
                name = lit newName,
                brand = lit newBrand,
                presentation = lit newPres,
                defaultUnit = lit newUnit,
                createdAt = row.createdAt,
                updatedAt = lit now
              },
          updateWhere = \_ row -> row.userId ==. lit owner &&. row.productId ==. lit pid,
          returning = Returning id
        }

deleteProduct :: Text -> UUID -> Pool -> IO (Either UsageError [UUID])
deleteProduct owner pid pool =
  use pool . statement () . run $
    delete
      Delete
        { from = productSchema,
          using = pure (),
          deleteWhere = \_ row -> row.userId ==. lit owner &&. row.productId ==. lit pid,
          returning = Returning (.productId)
        }

listProductPriceHistory ::
  Text ->
  UUID ->
  Pool ->
  IO (Either UsageError [(Store Result, ShoppingList Result, ShoppingListItem Result)])
listProductPriceHistory owner pid pool =
  use pool . statement () . run . select $ do
    item <- each shoppingListItemSchema
    where_ (item.productId ==. lit pid)
    lst <- each shoppingListSchema
    where_ (lst.shoppingListId ==. item.shoppingListId &&. lst.userId ==. lit owner)
    st <- each storeSchema
    where_ (st.storeId ==. lst.storeId &&. st.userId ==. lit owner)
    pure (st, lst, item)

-- ---------------------------------------------------------- Shopping Lists

listShoppingLists ::
  Text ->
  Maybe Text ->
  Maybe UUID ->
  Maybe Day ->
  Maybe Day ->
  Pool ->
  IO (Either UsageError [ShoppingList Result])
listShoppingLists owner mStatus mStoreId mFrom mTo pool =
  use pool . statement () . run . select . orderBy (((.shoppingDate) >$< desc) <> ((.createdAt) >$< desc)) $ do
    l <- each shoppingListSchema
    where_ (l.userId ==. lit owner)
    where_ (maybe (lit True) (\s -> l.status ==. lit s) mStatus)
    where_ (maybe (lit True) (\sid -> l.storeId ==. lit sid) mStoreId)
    where_ (maybe (lit True) (\d -> l.shoppingDate >=. lit d) mFrom)
    where_ (maybe (lit True) (\d -> l.shoppingDate <=. lit d) mTo)
    pure l

findShoppingList :: Text -> UUID -> Pool -> IO (Either UsageError [ShoppingList Result])
findShoppingList owner lid pool =
  use pool . statement () . run . select $ do
    l <- each shoppingListSchema
    where_ (l.userId ==. lit owner &&. l.shoppingListId ==. lit lid)
    pure l

insertShoppingListWithItems ::
  ShoppingList Result ->
  [ShoppingListItem Result] ->
  Pool ->
  IO (Either UsageError ())
insertShoppingListWithItems lst items pool =
  use pool . TxS.transaction TxS.ReadCommitted TxS.Write $ do
    Tx.statement () . run_ $
      insert Insert {into = shoppingListSchema, rows = values [lit lst], onConflict = Abort, returning = NoReturning}
    case items of
      [] -> pure ()
      xs ->
        Tx.statement () . run_ $
          insert Insert {into = shoppingListItemSchema, rows = values (map lit xs), onConflict = Abort, returning = NoReturning}

updateShoppingList ::
  Text ->
  UUID ->
  UUID ->
  Maybe Text ->
  Day ->
  Text ->
  Text ->
  Maybe Text ->
  UTCTime ->
  Pool ->
  IO (Either UsageError [ShoppingList Result])
updateShoppingList owner lid newStoreId newTitle newDate newCurrency newCategory newNotes now pool =
  use pool . statement () . run $
    update
      Update
        { target = shoppingListSchema,
          from = pure (),
          set = \_ row ->
            ShoppingList
              { shoppingListId = row.shoppingListId,
                userId = row.userId,
                storeId = lit newStoreId,
                title = lit newTitle,
                shoppingDate = lit newDate,
                currency = lit newCurrency,
                category = lit newCategory,
                status = row.status,
                expenseId = row.expenseId,
                notes = lit newNotes,
                createdAt = row.createdAt,
                updatedAt = lit now,
                completedAt = row.completedAt
              },
          updateWhere = \_ row -> row.userId ==. lit owner &&. row.shoppingListId ==. lit lid,
          returning = Returning id
        }

deleteShoppingList :: Text -> UUID -> Bool -> Pool -> IO (Either UsageError [UUID])
deleteShoppingList owner lid alsoDeleteExpense pool =
  use pool . TxS.transaction TxS.ReadCommitted TxS.Write $ do
    existing <- Tx.statement () . run . select $ do
      l <- each shoppingListSchema
      where_ (l.userId ==. lit owner &&. l.shoppingListId ==. lit lid)
      pure l
    case existing of
      [] -> pure []
      (l : _) -> do
        deleted <- Tx.statement () . run $
          delete
            Delete
              { from = shoppingListSchema,
                using = pure (),
                deleteWhere = \_ row -> row.userId ==. lit owner &&. row.shoppingListId ==. lit lid,
                returning = Returning (.shoppingListId)
              }
        case (alsoDeleteExpense, l.expenseId) of
          (True, Just eid) ->
            Tx.statement () . run_ $
              delete
                Delete
                  { from = expenseSchema,
                    using = pure (),
                    deleteWhere = \_ row -> row.userId ==. lit owner &&. row.expenseId ==. lit eid,
                    returning = NoReturning
                  }
          _ -> pure ()
        pure deleted

-- | Atomically mark a list completed and create or update its linked Expense.
completeShoppingListTx ::
  Text ->
  UUID ->
  Expense Result ->
  Bool -> -- ^ True if updating an existing linked expense, False to insert new
  UTCTime ->
  Pool ->
  IO (Either UsageError [ShoppingList Result])
completeShoppingListTx owner lid expRow updateExisting now pool =
  use pool . TxS.transaction TxS.ReadCommitted TxS.Write $ do
    if updateExisting
      then do
        updated <- Tx.statement () . run $
          update
            Update
              { target = expenseSchema,
                from = pure (),
                set = \_ row ->
                  Expense
                    { expenseId = row.expenseId,
                      userId = row.userId,
                      date = lit expRow.date,
                      spentTime = row.spentTime,
                      amount = lit expRow.amount,
                      currency = lit expRow.currency,
                      category = lit expRow.category,
                      description = lit expRow.description,
                      createdAt = row.createdAt,
                      updatedAt = lit now
                    },
                updateWhere = \_ row -> row.userId ==. lit owner &&. row.expenseId ==. lit expRow.expenseId,
                returning = Returning (.expenseId)
              }
        case updated of
          [] ->
            Tx.statement () . run_ $
              insert Insert {into = expenseSchema, rows = values [lit expRow], onConflict = Abort, returning = NoReturning}
          _ -> pure ()
      else
        Tx.statement () . run_ $
          insert Insert {into = expenseSchema, rows = values [lit expRow], onConflict = Abort, returning = NoReturning}
    Tx.statement () . run $
      update
        Update
          { target = shoppingListSchema,
            from = pure (),
            set = \_ row ->
              ShoppingList
                { shoppingListId = row.shoppingListId,
                  userId = row.userId,
                  storeId = row.storeId,
                  title = row.title,
                  shoppingDate = row.shoppingDate,
                  currency = row.currency,
                  category = row.category,
                  status = lit "completed",
                  expenseId = lit (Just expRow.expenseId),
                  notes = row.notes,
                  createdAt = row.createdAt,
                  updatedAt = lit now,
                  completedAt = lit (Just now)
                },
            updateWhere = \_ row -> row.userId ==. lit owner &&. row.shoppingListId ==. lit lid,
            returning = Returning id
          }

reopenShoppingList :: Text -> UUID -> UTCTime -> Pool -> IO (Either UsageError [ShoppingList Result])
reopenShoppingList owner lid now pool =
  use pool . statement () . run $
    update
      Update
        { target = shoppingListSchema,
          from = pure (),
          set = \_ row ->
            ShoppingList
              { shoppingListId = row.shoppingListId,
                userId = row.userId,
                storeId = row.storeId,
                title = row.title,
                shoppingDate = row.shoppingDate,
                currency = row.currency,
                category = row.category,
                status = lit "open",
                expenseId = row.expenseId,
                notes = row.notes,
                createdAt = row.createdAt,
                updatedAt = lit now,
                completedAt = lit Nothing
              },
          updateWhere = \_ row -> row.userId ==. lit owner &&. row.shoppingListId ==. lit lid,
          returning = Returning id
        }

syncLinkedExpense :: Text -> Expense Result -> UTCTime -> Pool -> IO (Either UsageError [UUID])
syncLinkedExpense owner expRow now pool =
  use pool . statement () . run $
    update
      Update
        { target = expenseSchema,
          from = pure (),
          set = \_ row ->
            Expense
              { expenseId = row.expenseId,
                userId = row.userId,
                date = lit expRow.date,
                spentTime = row.spentTime,
                amount = lit expRow.amount,
                currency = lit expRow.currency,
                category = lit expRow.category,
                description = lit expRow.description,
                createdAt = row.createdAt,
                updatedAt = lit now
              },
          updateWhere = \_ row -> row.userId ==. lit owner &&. row.expenseId ==. lit expRow.expenseId,
          returning = Returning (.expenseId)
        }

-- ---------------------------------------------------------- Shopping Items

itemOrder :: Order (ShoppingListItem Expr)
itemOrder = ((.position) >$< asc) <> ((.createdAt) >$< asc)

listItemsOfList :: UUID -> Pool -> IO (Either UsageError [ShoppingListItem Result])
listItemsOfList lid pool =
  use pool . statement () . run . select . orderBy itemOrder $ do
    i <- each shoppingListItemSchema
    where_ (i.shoppingListId ==. lit lid)
    pure i

listItemsOfUser :: Text -> Pool -> IO (Either UsageError [ShoppingListItem Result])
listItemsOfUser owner pool =
  use pool . statement () . run . select . orderBy itemOrder $ do
    l <- each shoppingListSchema
    where_ (l.userId ==. lit owner)
    i <- each shoppingListItemSchema
    where_ (i.shoppingListId ==. l.shoppingListId)
    pure i

findItem :: UUID -> UUID -> Pool -> IO (Either UsageError [ShoppingListItem Result])
findItem lid iid pool =
  use pool . statement () . run . select $ do
    i <- each shoppingListItemSchema
    where_ (i.shoppingListId ==. lit lid &&. i.itemId ==. lit iid)
    pure i

nextItemPosition :: UUID -> Pool -> IO (Either UsageError Int32)
nextItemPosition lid pool =
  fmap (\xs -> case xs of [] -> 0; _ -> maximum xs + 1)
    <$> ( use pool . statement () . run . select $ do
            i <- each shoppingListItemSchema
            where_ (i.shoppingListId ==. lit lid)
            pure i.position
        )

insertItem :: ShoppingListItem Result -> Pool -> IO (Either UsageError [ShoppingListItem Result])
insertItem row pool =
  use pool . statement () . run $
    insert Insert {into = shoppingListItemSchema, rows = values [lit row], onConflict = Abort, returning = Returning id}

updateItem ::
  UUID ->
  UUID ->
  Text ->
  Scientific ->
  Maybe Scientific ->
  Maybe Scientific ->
  Bool ->
  Maybe Text ->
  UTCTime ->
  Pool ->
  IO (Either UsageError [ShoppingListItem Result])
updateItem lid iid newUnit newQty newUnitPrice newTotalPrice newPurchased newNotes now pool =
  use pool . statement () . run $
    update
      Update
        { target = shoppingListItemSchema,
          from = pure (),
          set = \_ row ->
            ShoppingListItem
              { itemId = row.itemId,
                shoppingListId = row.shoppingListId,
                productId = row.productId,
                unit = lit newUnit,
                quantity = lit newQty,
                unitPrice = lit newUnitPrice,
                totalPrice = lit newTotalPrice,
                purchased = lit newPurchased,
                notes = lit newNotes,
                position = row.position,
                createdAt = row.createdAt,
                updatedAt = lit now
              },
          updateWhere = \_ row -> row.shoppingListId ==. lit lid &&. row.itemId ==. lit iid,
          returning = Returning id
        }

deleteItem :: UUID -> UUID -> Pool -> IO (Either UsageError [UUID])
deleteItem lid iid pool =
  use pool . statement () . run $
    delete
      Delete
        { from = shoppingListItemSchema,
          using = pure (),
          deleteWhere = \_ row -> row.shoppingListId ==. lit lid &&. row.itemId ==. lit iid,
          returning = Returning (.itemId)
        }
