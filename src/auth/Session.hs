{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | Cookie sessions (the token-handler pattern, done in-house).
--
-- Sign-in creates a random 256-bit token. The browser gets it in the httpOnly
-- @wanaka_session@ cookie (SameSite=Lax); the @sessions@ table stores only its
-- SHA-256, with the user and an expiry. Routes marked 'SessionAuth' resolve the
-- cookie to a 'CurrentUser' or answer 401 before the handler runs.
module Session
  ( SessionAuth,
    SessionConfig (..),
    CurrentUser (..),
    cookieName,
    newSessionToken,
    hashToken,
    tokenFromCookies,
    sessionCookie,
    expiredCookie,
    authHandler,
  )
where

import Control.Lens ((&), (.~))
import Control.Monad.IO.Class (liftIO)
import Crypto.Hash (Digest, SHA256, hash)
import Crypto.Random (getRandomBytes)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertToBase)
import Data.ByteString (ByteString)
import qualified Data.HashMap.Strict.InsOrd as IOHM
import Data.OpenApi
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (NominalDiffTime, getCurrentTime)
import Hasql.Pool (Pool)
import Network.HTTP.Types (hCookie)
import Network.Wai (Request, requestHeaders)
import Servant
import Servant.OpenApi (HasOpenApi (..))
import Servant.Server.Experimental.Auth (AuthHandler, AuthServerData, mkAuthHandler)
import Web.Cookie

import ApiError (throwApiError)
import DbRun (runDb)
import SessionRepo (findActiveSession)
import Tables (User (..))

-- | Combinator for routes that need a signed-in user.
type SessionAuth = AuthProtect "session"

type instance AuthServerData SessionAuth = CurrentUser

data SessionConfig = SessionConfig
  { ttl :: NominalDiffTime, -- ^ sign-in without "remember me" (browser-session cookie)
    rememberTtl :: NominalDiffTime, -- ^ sign-in with "remember me" (persistent cookie)
    secureCookie :: Bool -- ^ add the Secure attribute (HTTPS deployments)
  }

-- | The signed-in user, resolved from the session cookie.
data CurrentUser = CurrentUser
  { userId :: Text,
    username :: Text,
    tokenHash :: Text
  }

cookieName :: ByteString
cookieName = "wanaka_session"

-- | A fresh random token (for the cookie) and its hash (for the database).
newSessionToken :: IO (Text, Text)
newSessionToken = do
  bytes :: ByteString <- getRandomBytes 32
  let token = decodeUtf8 (convertToBase Base64URLUnpadded bytes)
  pure (token, hashToken token)

-- | Hex SHA-256: a leaked sessions table can't be replayed as cookies.
hashToken :: Text -> Text
hashToken token = T.pack (show (hash (encodeUtf8 token) :: Digest SHA256))

-- | The session token from a raw @Cookie@ header, if present and non-empty.
tokenFromCookies :: ByteString -> Maybe Text
tokenFromCookies header = case lookup cookieName (parseCookies header) of
  Just v | v /= "" -> Just (decodeUtf8 v)
  _ -> Nothing

-- | The cookie set at sign-in. Without "remember me" it has no Max-Age, so the
-- browser drops it when it closes; the server expiry applies either way.
sessionCookie :: SessionConfig -> Bool -> Text -> SetCookie
sessionCookie cfg remember token =
  (baseCookie cfg)
    { setCookieValue = encodeUtf8 token,
      setCookieMaxAge = if remember then Just (realToFrac cfg.rememberTtl) else Nothing
    }

-- | Clears the cookie (sign-out).
expiredCookie :: SessionConfig -> SetCookie
expiredCookie cfg = (baseCookie cfg) {setCookieValue = "", setCookieMaxAge = Just 0}

baseCookie :: SessionConfig -> SetCookie
baseCookie cfg =
  defaultSetCookie
    { setCookieName = cookieName,
      setCookiePath = Just "/",
      setCookieHttpOnly = True,
      setCookieSameSite = Just sameSiteLax,
      setCookieSecure = cfg.secureCookie
    }

authHandler :: Pool -> AuthHandler Request CurrentUser
authHandler pool = mkAuthHandler $ \req -> do
  token <- maybe unauthorized pure (lookup hCookie (requestHeaders req) >>= tokenFromCookies)
  now <- liftIO getCurrentTime
  let h = hashToken token
  runDb "SESSION" (findActiveSession h now pool) >>= \case
    ((_, u) : _) -> pure CurrentUser {userId = u.userId, username = u.username, tokenHash = h}
    [] -> unauthorized
  where
    unauthorized = throwApiError err401 "UNAUTHORIZED" "Sign in to continue."

-- | OpenAPI: routes under 'SessionAuth' need the session cookie.
instance (HasOpenApi sub) => HasOpenApi (AuthProtect "session" :> sub) where
  toOpenApi _ =
    toOpenApi (Proxy :: Proxy sub)
      & components . securitySchemes
        .~ SecurityDefinitions
          ( IOHM.fromList
              [ ( "sessionCookie",
                  SecurityScheme
                    (SecuritySchemeApiKey (ApiKeyParams "wanaka_session" ApiKeyCookie))
                    (Just "httpOnly session cookie set by POST /api/auth/login")
                )
              ]
          )
      & allOperations . security .~ [SecurityRequirement (IOHM.fromList [("sessionCookie", [])])]
