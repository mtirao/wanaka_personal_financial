-- | Sign-in, sign-out and "who am I". Replaces wanaka_bff's /api/auth routes and
-- wanaka_authentication's login: credentials are checked against @users@
-- (bcrypt) and the session lives in @sessions@.
module AuthController (CookieHeaders, loginHandler, logoutHandler, meHandler) where

import Control.Monad.IO.Class (liftIO)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time (addUTCTime, getCurrentTime)
import Hasql.Pool (Pool)
import Servant
import Web.Cookie (SetCookie)

import ApiError (throwApiError)
import AuthDTO
import DbRun (runDb)
import Password (burnVerification, verifyPassword)
import Session
import SessionRepo
import Tables (Session (..), User (..))
import UserRepo (findUserByUsername)

type CookieHeaders a = Headers '[Header "Set-Cookie" SetCookie] a

invalidCredentials :: Handler a
invalidCredentials = throwApiError err401 "INVALID_CREDENTIALS" "Username or password is incorrect."

loginHandler :: Pool -> SessionConfig -> LoginRequest -> Handler (CookieHeaders UserResponse)
loginHandler pool cfg body = do
  let name = T.strip (fromMaybe "" (nonBlank body.username <> nonBlank body.email))
  user <-
    if T.null name || T.null body.password
      then invalidCredentials
      else
        runDb "USER" (findUserByUsername name pool) >>= \case
          (u : _)
            | verifyPassword body.password u.passwordHash -> pure u
            | otherwise -> invalidCredentials
          [] -> burnVerification body.password `seq` invalidCredentials
  if user.status /= "enabled"
    then throwApiError err403 "ACCOUNT_DISABLED" "This account is disabled."
    else do
      now <- liftIO getCurrentTime
      let remember = fromMaybe False body.rememberMe
          lifetime = if remember then cfg.rememberTtl else cfg.ttl
      (token, h) <- liftIO newSessionToken
      runDb "SESSION" (deleteExpiredSessions now pool)
      runDb "SESSION" $
        insertSession Session {tokenHash = h, userId = user.userId, createdAt = now, expiresAt = addUTCTime lifetime now} pool
      pure $
        addHeader (sessionCookie cfg remember token) $
          UserResponse UserDTO {key = user.userId, username = user.username}
  where
    nonBlank = \case
      Just t | not (T.null (T.strip t)) -> Just t
      _ -> Nothing

-- | Ends the session named by the cookie (if any) and clears the cookie. Never fails
-- for a missing or unknown session, so the client can always sign out.
logoutHandler :: Pool -> SessionConfig -> Maybe Text -> Handler (CookieHeaders LogoutResponse)
logoutHandler pool cfg cookieHeader = do
  case cookieHeader >>= tokenFromCookies . encodeUtf8 of
    Just token -> runDb "SESSION" (deleteSession (hashToken token) pool)
    Nothing -> pure ()
  pure (addHeader (expiredCookie cfg) (LogoutResponse True))

meHandler :: CurrentUser -> Handler UserResponse
meHandler cu = pure (UserResponse UserDTO {key = cu.userId, username = cu.username})
