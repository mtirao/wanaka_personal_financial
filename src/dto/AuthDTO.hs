-- | Sign-in / session payloads. Shapes match what the React app's
-- @features/auth/api.ts@ reads (it used to get them from wanaka_bff).
module AuthDTO (LoginRequest (..), UserDTO (..), UserResponse (..), LogoutResponse (..)) where

import Data.Aeson
import Data.OpenApi (ToSchema (..), genericDeclareNamedSchema)
import Data.Text (Text)
import GHC.Generics (Generic)

import JsonOptions (schemaOptions)

-- | @{ username, password, rememberMe? }@; @email@ is accepted in place of @username@.
data LoginRequest = LoginRequest
  { username :: Maybe Text,
    email :: Maybe Text,
    password :: Text,
    rememberMe :: Maybe Bool
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON LoginRequest where
  parseJSON = withObject "LoginRequest" $ \o ->
    LoginRequest <$> o .:? "username" <*> o .:? "email" <*> o .: "password" <*> o .:? "rememberMe"

instance ToSchema LoginRequest where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | @key@ is serialized as @"id"@ (see JsonOptions).
data UserDTO = UserDTO {key :: Text, username :: Text}
  deriving stock (Eq, Show, Generic)

instance ToJSON UserDTO where
  toJSON u = object ["id" .= u.key, "username" .= u.username]

instance ToSchema UserDTO where declareNamedSchema = genericDeclareNamedSchema schemaOptions

-- | @{ user }@
newtype UserResponse = UserResponse {user :: UserDTO}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)

instance ToSchema UserResponse

-- | @{ ok: true }@
newtype LogoutResponse = LogoutResponse {ok :: Bool}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)

instance ToSchema LogoutResponse
