-- | Handlers for assets/debts and their valuations. @owner@ is the
-- signed-in user's id; items of other users are reported as not found.
module HoldingController
  ( listAssetsHandler,
    createAssetHandler,
    getAssetHandler,
    updateAssetHandler,
    patchAssetHandler,
    deleteAssetHandler,
    listValuationsHandler,
    listAllValuationsHandler,
    createValuationHandler,
    getValuationHandler,
    updateValuationHandler,
    patchValuationHandler,
    deleteValuationHandler,
    -- * Pure helpers (exported for unit tests)
    toAssetDTO,
    toValuationDTO,
    moneyChecks,
    valuationChecks,
    createAssetChecks,
    updateAssetChecks,
  )
where

import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as Map
import Data.List (sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Ratio (denominator)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, getCurrentTime, utctDay)
import Data.UUID (UUID)
import Data.UUID.V4 (nextRandom)
import Hasql.Pool (Pool)
import Rel8 (Result)
import Servant

import ApiError (throwApiError)
import DbRun (runDb, runDbUnique)
import HoldingDTO
import HoldingRepo
import Tables
import Validation

assetNotFound :: Handler a
assetNotFound = throwApiError err404 "ASSET_NOT_FOUND" "No asset or debt with this id."

valuationNotFound :: Handler a
valuationNotFound = throwApiError err404 "VALUATION_NOT_FOUND" "No valuation with this id for this item."

duplicateDate :: (Text, Text)
duplicateDate = ("VALUATION_ALREADY_EXISTS", "This item already has a value recorded on that date.")

-- ------------------------------------------------------------------ DTOs

-- | Current value = the valuation with the latest valuedAt (ties: latest created).
toAssetDTO :: Asset Result -> [Valuation Result] -> AssetDTO
toAssetDTO a vals =
  let sorted = sortOn (\v -> Down (v.valuedAt, v.createdAt)) vals
      current = listToMaybe sorted
   in AssetDTO
        { key = a.assetId,
          kind = fromMaybe KindAsset (kindFromText a.kind),
          name = a.name,
          category = a.category,
          currency = a.currency,
          notes = a.notes,
          createdAt = a.createdAt,
          updatedAt = a.updatedAt,
          currentValue = maybe 0 (.value) current,
          currentValueDate = maybe (utctDay a.createdAt) (.valuedAt) current,
          previousValue = (.value) <$> listToMaybe (drop 1 sorted)
        }

toValuationDTO :: Valuation Result -> ValuationDTO
toValuationDTO v =
  ValuationDTO
    { key = v.valuationId,
      assetId = v.assetId,
      value = v.value,
      valuedAt = v.valuedAt,
      note = v.note,
      createdAt = v.createdAt
    }

-- ------------------------------------------------------------ validation

-- | Amounts are stored as numeric(20,2).
moneyChecks :: Text -> Scientific -> [Check]
moneyChecks field amount =
  [ check (amount >= 0 && amount <= 1e15) field "Must be between 0 and 1,000,000,000,000,000",
    check (denominator (toRational amount * 100) == 1) field "Use at most 2 decimal places"
  ]

valuationChecks :: Day -> Scientific -> Day -> Maybe Text -> [Check]
valuationChecks now value valuedAt note =
  moneyChecks "value" value ++ [notFuture now "valuedAt" valuedAt, optionalText "note" 500 note]

createAssetChecks :: Day -> CreateAssetRequest -> [Check]
createAssetChecks now req =
  [ requireText "name" 80 req.name,
    oneOf "category" (categoriesFor req.kind) req.category,
    currencyCode req.currency,
    optionalText "notes" 500 req.notes
  ]
    ++ valuationChecks now req.value req.valuedAt Nothing

updateAssetChecks :: HoldingKind -> UpdateAssetRequest -> [Check]
updateAssetChecks kind req =
  [ requireText "name" 80 req.name,
    oneOf "category" (categoriesFor kind) req.category,
    optionalText "notes" 500 req.notes
  ]

requireAsset :: Pool -> Text -> UUID -> Handler (Asset Result)
requireAsset pool owner aid =
  runDb "ASSET" (findAsset owner aid pool) >>= \case
    [] -> assetNotFound
    (a : _) -> pure a

-- ---------------------------------------------------------------- assets

listAssetsHandler :: Pool -> Text -> Maybe HoldingKind -> Handler [AssetDTO]
listAssetsHandler pool owner kindFilter = do
  assets <- runDb "ASSET" (listAssets owner (kindToText <$> kindFilter) pool)
  vals <- runDb "VALUATION" (listValuationsOfUser owner pool)
  let byAsset = Map.fromListWith (flip (++)) [(v.assetId, [v]) | v <- vals]
  pure [toAssetDTO a (Map.findWithDefault [] a.assetId byAsset) | a <- assets]

createAssetHandler :: Pool -> Text -> CreateAssetRequest -> Handler AssetDTO
createAssetHandler pool owner req = do
  now <- today
  runChecks (createAssetChecks now req)
  stamp <- liftIO getCurrentTime
  aid <- liftIO nextRandom
  vid <- liftIO nextRandom
  let asset =
        Asset
          { assetId = aid,
            userId = owner,
            kind = kindToText req.kind,
            name = T.strip req.name,
            category = req.category,
            currency = req.currency,
            notes = normalizeOptional req.notes,
            createdAt = stamp,
            updatedAt = stamp
          }
      valuation =
        Valuation
          { valuationId = vid,
            assetId = aid,
            value = req.value,
            valuedAt = req.valuedAt,
            note = Nothing,
            createdAt = stamp
          }
  runDb "ASSET" (insertAssetWithValuation asset valuation pool)
  pure (toAssetDTO asset [valuation])

getAssetHandler :: Pool -> Text -> UUID -> Handler AssetDTO
getAssetHandler pool owner aid = do
  asset <- requireAsset pool owner aid
  toAssetDTO asset <$> runDb "VALUATION" (listValuations aid pool)

updateAssetHandler :: Pool -> Text -> UUID -> UpdateAssetRequest -> Handler AssetDTO
updateAssetHandler pool owner aid req = do
  existing <- requireAsset pool owner aid
  let kind = fromMaybe KindAsset (kindFromText existing.kind)
  runChecks (updateAssetChecks kind req)
  stamp <- liftIO getCurrentTime
  runDb "ASSET" (updateAsset owner aid (T.strip req.name) req.category (normalizeOptional req.notes) stamp pool) >>= \case
    [] -> assetNotFound
    (updated : _) -> toAssetDTO updated <$> runDb "VALUATION" (listValuations aid pool)

-- | Partial update: missing fields keep their stored values, then the same rules as PUT apply.
patchAssetHandler :: Pool -> Text -> UUID -> PatchAssetRequest -> Handler AssetDTO
patchAssetHandler pool owner aid patch = do
  existing <- requireAsset pool owner aid
  updateAssetHandler pool owner aid
    UpdateAssetRequest
      { name = fromMaybe existing.name patch.name,
        category = fromMaybe existing.category patch.category,
        notes = fromMaybe existing.notes patch.notes
      }

deleteAssetHandler :: Pool -> Text -> UUID -> Handler NoContent
deleteAssetHandler pool owner aid =
  runDb "ASSET" (deleteAsset owner aid pool) >>= \case
    [] -> assetNotFound
    _ -> pure NoContent

-- ------------------------------------------------------------ valuations

listValuationsHandler :: Pool -> Text -> UUID -> Handler [ValuationDTO]
listValuationsHandler pool owner aid = do
  _ <- requireAsset pool owner aid
  map toValuationDTO <$> runDb "VALUATION" (listValuations aid pool)

-- | Every valuation of every asset/debt the owner has, newest valuedAt first
-- (one call for aggregations such as the net-worth history).
listAllValuationsHandler :: Pool -> Text -> Handler [ValuationDTO]
listAllValuationsHandler pool owner =
  map toValuationDTO <$> runDb "VALUATION" (listValuationsOfUser owner pool)

createValuationHandler :: Pool -> Text -> UUID -> ValuationRequest -> Handler ValuationDTO
createValuationHandler pool owner aid req = do
  _ <- requireAsset pool owner aid
  now <- today
  runChecks (valuationChecks now req.value req.valuedAt req.note)
  stamp <- liftIO getCurrentTime
  vid <- liftIO nextRandom
  let valuation =
        Valuation
          { valuationId = vid,
            assetId = aid,
            value = req.value,
            valuedAt = req.valuedAt,
            note = normalizeOptional req.note,
            createdAt = stamp
          }
  uncurry (runDbUnique "VALUATION") duplicateDate (insertValuation valuation pool) >>= \case
    (v : _) -> pure (toValuationDTO v)
    [] -> pure (toValuationDTO valuation)

getValuationHandler :: Pool -> Text -> UUID -> UUID -> Handler ValuationDTO
getValuationHandler pool owner aid vid = do
  _ <- requireAsset pool owner aid
  runDb "VALUATION" (findValuation aid vid pool) >>= \case
    [] -> valuationNotFound
    (v : _) -> pure (toValuationDTO v)

updateValuationHandler :: Pool -> Text -> UUID -> UUID -> ValuationRequest -> Handler ValuationDTO
updateValuationHandler pool owner aid vid req = do
  _ <- requireAsset pool owner aid
  now <- today
  runChecks (valuationChecks now req.value req.valuedAt req.note)
  uncurry (runDbUnique "VALUATION") duplicateDate (updateValuation aid vid req.value req.valuedAt (normalizeOptional req.note) pool) >>= \case
    [] -> valuationNotFound
    (v : _) -> pure (toValuationDTO v)

-- | Partial update of a valuation; missing fields keep their stored values.
patchValuationHandler :: Pool -> Text -> UUID -> UUID -> PatchValuationRequest -> Handler ValuationDTO
patchValuationHandler pool owner aid vid patch = do
  _ <- requireAsset pool owner aid
  existing <-
    runDb "VALUATION" (findValuation aid vid pool) >>= \case
      [] -> valuationNotFound
      (v : _) -> pure v
  updateValuationHandler pool owner aid vid
    ValuationRequest
      { value = fromMaybe existing.value patch.value,
        valuedAt = fromMaybe existing.valuedAt patch.valuedAt,
        note = fromMaybe existing.note patch.note
      }

deleteValuationHandler :: Pool -> Text -> UUID -> UUID -> Handler NoContent
deleteValuationHandler pool owner aid vid = do
  _ <- requireAsset pool owner aid
  runDb "VALUATION" (deleteValuationUnlessLast aid vid pool) >>= \case
    ValuationDeleted -> pure NoContent
    ValuationNotFound -> valuationNotFound
    LastValuation ->
      throwApiError err409 "LAST_VALUATION" "An item must keep at least one value; delete the item instead."
