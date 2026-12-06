-- | The signed-in user's profile (formerly wanaka_profiles' /profile/me).
module ProfileController
  ( getProfileHandler,
    createProfileHandler,
    updateProfileHandler,
    -- * Pure helpers (exported for unit tests)
    profileChecks,
    toDTO,
    fromDTO,
  )
where

import Data.Text (Text)
import Hasql.Pool (Pool)
import Rel8 (Result)
import Servant

import ApiError (throwApiError)
import DbRun (runDb, runDbUnique)
import ProfileDTO
import ProfileRepo
import Tables (Profile (..))
import Validation (Check, optionalText, runChecks)

profileNotFound :: Handler a
profileNotFound = throwApiError err404 "PROFILE_NOT_FOUND" "No profile exists for this user."

getProfileHandler :: Pool -> Text -> Handler ProfileDTO
getProfileHandler pool owner =
  runDb "PROFILE" (findProfile owner pool) >>= \case
    (p : _) -> pure (toDTO p)
    [] -> profileNotFound

createProfileHandler :: Pool -> Text -> ProfileDTO -> Handler NoContent
createProfileHandler pool owner body = do
  validate body
  runDbUnique "PROFILE" "PROFILE_ALREADY_EXISTS" "A profile already exists for this user." $
    insertProfile (fromDTO owner body) pool
  pure NoContent

updateProfileHandler :: Pool -> Text -> ProfileDTO -> Handler NoContent
updateProfileHandler pool owner body = do
  validate body
  runDb "PROFILE" (updateProfile (fromDTO owner body) pool) >>= \case
    [] -> profileNotFound
    _ -> pure NoContent

-- | The React app validates the details; here only generous length caps.
profileChecks :: ProfileDTO -> [Check]
profileChecks p =
  [ optionalText field 200 (Just value)
    | (field, value) <-
        [ ("firstname", p.firstName),
          ("lastname", p.lastName),
          ("email", p.email),
          ("cellphone", p.cellPhone),
          ("phone", p.phone),
          ("gender", p.gender),
          ("address", p.address),
          ("city", p.city)
        ]
  ]

validate :: ProfileDTO -> Handler ()
validate = runChecks . profileChecks

toDTO :: Profile Result -> ProfileDTO
toDTO p =
  ProfileDTO
    { firstName = p.firstName,
      lastName = p.lastName,
      email = p.email,
      cellPhone = p.cellPhone,
      phone = p.phone,
      gender = p.gender,
      address = p.address,
      city = p.city
    }

fromDTO :: Text -> ProfileDTO -> Profile Result
fromDTO owner p =
  Profile
    { userId = owner,
      firstName = p.firstName,
      lastName = p.lastName,
      email = p.email,
      cellPhone = p.cellPhone,
      phone = p.phone,
      gender = p.gender,
      address = p.address,
      city = p.city
    }
