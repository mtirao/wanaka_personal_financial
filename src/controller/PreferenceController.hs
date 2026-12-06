-- | Handlers for the caller's preferences. Users who never saved any get
-- 'defaultPreferences'; PUT/PATCH create the row on first save.
module PreferenceController (getPreferencesHandler, putPreferencesHandler, patchPreferencesHandler) where

import Control.Monad.IO.Class (liftIO)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Hasql.Pool (Pool)
import Servant (Handler)

import DbRun (runDb)
import PreferenceRepo
import PreferencesDTO
import Tables
import Validation

getPreferencesHandler :: Pool -> Text -> Handler Preferences
getPreferencesHandler pool owner =
  runDb "PREFERENCES" (findPreferences owner pool) >>= \case
    [] -> pure defaultPreferences
    (p : _) -> pure Preferences {baseCurrency = p.baseCurrency}

putPreferencesHandler :: Pool -> Text -> Preferences -> Handler Preferences
putPreferencesHandler pool owner prefs = do
  runChecks [currencyCodeField "baseCurrency" prefs.baseCurrency]
  stamp <- liftIO getCurrentTime
  let row = Preference {userId = owner, baseCurrency = prefs.baseCurrency, updatedAt = stamp}
  runDb "PREFERENCES" (upsertPreferences row pool) >>= \case
    (p : _) -> pure Preferences {baseCurrency = p.baseCurrency}
    [] -> pure prefs

patchPreferencesHandler :: Pool -> Text -> PatchPreferencesRequest -> Handler Preferences
patchPreferencesHandler pool owner patch = do
  current <- getPreferencesHandler pool owner
  putPreferencesHandler pool owner Preferences {baseCurrency = fromMaybe current.baseCurrency patch.baseCurrency}
