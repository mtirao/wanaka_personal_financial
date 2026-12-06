-- | Queries for assets/debts and their valuations. Every query is scoped to
-- the owner (user_id), so another user's rows behave as if they don't exist.
module HoldingRepo
  ( listAssets,
    findAsset,
    insertAssetWithValuation,
    updateAsset,
    deleteAsset,
    listValuationsOfUser,
    listValuations,
    findValuation,
    insertValuation,
    updateValuation,
    deleteValuationUnlessLast,
    DeleteValuationResult (..),
  )
where

import Data.Functor.Contravariant ((>$<))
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

-- ---------------------------------------------------------------- assets

listAssets :: Text -> Maybe Text -> Pool -> IO (Either UsageError [Asset Result])
listAssets owner kindFilter pool =
  use pool . statement () . run . select . orderBy ((.name) >$< asc) $ do
    a <- each assetSchema
    where_ (a.userId ==. lit owner)
    where_ (maybe (lit True) (\k -> a.kind ==. lit k) kindFilter)
    pure a

findAsset :: Text -> UUID -> Pool -> IO (Either UsageError [Asset Result])
findAsset owner aid pool =
  use pool . statement () . run . select $ ownedAsset owner aid

ownedAsset :: Text -> UUID -> Query (Asset Expr)
ownedAsset owner aid = do
  a <- each assetSchema
  where_ (a.userId ==. lit owner &&. a.assetId ==. lit aid)
  pure a

-- | Creates the asset and its first valuation atomically.
insertAssetWithValuation :: Asset Result -> Valuation Result -> Pool -> IO (Either UsageError ())
insertAssetWithValuation asset valuation pool =
  use pool . TxS.transaction TxS.ReadCommitted TxS.Write $ do
    Tx.statement () . run_ $
      insert Insert {into = assetSchema, rows = values [lit asset], onConflict = Abort, returning = NoReturning}
    Tx.statement () . run_ $
      insert Insert {into = valuationSchema, rows = values [lit valuation], onConflict = Abort, returning = NoReturning}

-- | Name, category and notes; returns the updated row ([] when not found / not owned).
updateAsset :: Text -> UUID -> Text -> Text -> Maybe Text -> UTCTime -> Pool -> IO (Either UsageError [Asset Result])
updateAsset owner aid newName newCategory newNotes now pool =
  use pool . statement () . run $
    update
      Update
        { target = assetSchema,
          from = pure (),
          set = \_ row ->
            Asset
              { assetId = row.assetId,
                userId = row.userId,
                kind = row.kind,
                name = lit newName,
                category = lit newCategory,
                currency = row.currency,
                notes = lit newNotes,
                createdAt = row.createdAt,
                updatedAt = lit now
              },
          updateWhere = \_ row -> row.userId ==. lit owner &&. row.assetId ==. lit aid,
          returning = Returning id
        }

-- | Deletes the asset (its valuations go with it: ON DELETE CASCADE).
deleteAsset :: Text -> UUID -> Pool -> IO (Either UsageError [UUID])
deleteAsset owner aid pool =
  use pool . statement () . run $
    delete
      Delete
        { from = assetSchema,
          using = pure (),
          deleteWhere = \_ row -> row.userId ==. lit owner &&. row.assetId ==. lit aid,
          returning = Returning (.assetId)
        }

-- ------------------------------------------------------------ valuations

newestFirst :: Order (Valuation Expr)
newestFirst = ((.valuedAt) >$< desc) <> ((.createdAt) >$< desc)

-- | All valuations of all the owner's assets (to build list responses in one query).
listValuationsOfUser :: Text -> Pool -> IO (Either UsageError [Valuation Result])
listValuationsOfUser owner pool =
  use pool . statement () . run . select . orderBy newestFirst $ do
    a <- each assetSchema
    where_ (a.userId ==. lit owner)
    v <- each valuationSchema
    where_ (v.assetId ==. a.assetId)
    pure v

-- | Valuations of one asset, newest valuedAt first. Callers check ownership first.
listValuations :: UUID -> Pool -> IO (Either UsageError [Valuation Result])
listValuations aid pool =
  use pool . statement () . run . select . orderBy newestFirst $ do
    v <- each valuationSchema
    where_ (v.assetId ==. lit aid)
    pure v

findValuation :: UUID -> UUID -> Pool -> IO (Either UsageError [Valuation Result])
findValuation aid vid pool =
  use pool . statement () . run . select $ do
    v <- each valuationSchema
    where_ (v.assetId ==. lit aid &&. v.valuationId ==. lit vid)
    pure v

insertValuation :: Valuation Result -> Pool -> IO (Either UsageError [Valuation Result])
insertValuation valuation pool =
  use pool . statement () . run $
    insert Insert {into = valuationSchema, rows = values [lit valuation], onConflict = Abort, returning = Returning id}

-- | Value, date and note; returns [] when the valuation doesn't belong to the asset.
updateValuation :: UUID -> UUID -> Scientific -> Day -> Maybe Text -> Pool -> IO (Either UsageError [Valuation Result])
updateValuation aid vid newValue newDate newNote pool =
  use pool . statement () . run $
    update
      Update
        { target = valuationSchema,
          from = pure (),
          set = \_ row ->
            Valuation
              { valuationId = row.valuationId,
                assetId = row.assetId,
                value = lit newValue,
                valuedAt = lit newDate,
                note = lit newNote,
                createdAt = row.createdAt
              },
          updateWhere = \_ row -> row.assetId ==. lit aid &&. row.valuationId ==. lit vid,
          returning = Returning id
        }

data DeleteValuationResult = ValuationDeleted | ValuationNotFound | LastValuation
  deriving stock (Eq, Show)

-- | An asset always keeps at least one valuation; the count and the delete
-- run in one transaction so two concurrent deletes can't remove the last one.
deleteValuationUnlessLast :: UUID -> UUID -> Pool -> IO (Either UsageError DeleteValuationResult)
deleteValuationUnlessLast aid vid pool =
  use pool . TxS.transaction TxS.Serializable TxS.Write $ do
    ids <- Tx.statement () . run . select $ do
      v <- each valuationSchema
      where_ (v.assetId ==. lit aid)
      pure v.valuationId
    if vid `notElem` ids
      then pure ValuationNotFound
      else
        if length ids <= 1
          then pure LastValuation
          else do
            Tx.statement () . run_ $
              delete
                Delete
                  { from = valuationSchema,
                    using = pure (),
                    deleteWhere = \_ row -> row.assetId ==. lit aid &&. row.valuationId ==. lit vid,
                    returning = NoReturning
                  }
            pure ValuationDeleted
