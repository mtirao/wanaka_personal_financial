module Main where

import Control.Exception (bracket_)
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Char (toLower)
import qualified Data.Configurator as C
import qualified Data.Configurator.Types as C
import Data.Maybe (fromMaybe)
import Data.Text (Text, pack)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (getCurrentTime)
import qualified Data.UUID as UUID
import Data.UUID.V4 (nextRandom)
import qualified Hasql.Connection.Setting as Setting
import qualified Hasql.Connection.Setting.Connection as ConnSetting
import qualified Hasql.Pool as P
import qualified Hasql.Pool.Config as PoolConfig
import Network.Wai.Handler.Warp (run)
import System.Environment (getArgs, lookupEnv)
import System.Exit (die)
import System.IO (hFlush, hGetEcho, hIsTerminalDevice, hPutStrLn, hSetEcho, stderr, stdin, stdout)
import Text.Read (readMaybe)

import ApiDocs (apiSpecJson)
import DbError (DbFailure (..), classifyDbError)
import Password (hashPassword)
import Server (appWithStatic)
import Session (SessionConfig (..))
import Tables (User (..))
import UserRepo (insertUser, setPasswordHash)

data DbConfig = DbConfig
  { dbName :: String
  , dbUser :: String
  , dbPassword :: String
  , dbHost :: String
  , dbPort :: Int
  , dbSslMode :: Maybe String
  }

lookupNonEmptyEnv :: String -> IO (Maybe String)
lookupNonEmptyEnv key = do
  val <- lookupEnv key
  pure $ case val of
    Just s | not (null s) -> Just s
    _ -> Nothing

parseBool :: String -> Maybe Bool
parseBool s = case map toLower s of
  "true" -> Just True
  "1" -> Just True
  "yes" -> Just True
  "false" -> Just False
  "0" -> Just False
  "no" -> Just False
  _ -> Nothing

formatLibpqConnString :: DbConfig -> Text
formatLibpqConnString conf =
  pack . unwords $
    [ kv "host" (dbHost conf)
    , kv "port" (show (dbPort conf))
    , kv "user" (dbUser conf)
    , kv "password" (dbPassword conf)
    , kv "dbname" (dbName conf)
    ]
      ++ maybe [] (\m -> [kv "sslmode" m]) (dbSslMode conf)
 where
  -- libpq keyword/value string; values are quoted so an empty password parses
  kv k v = k ++ "='" ++ concatMap esc v ++ "'"
  esc c = if c == '\\' || c == '\'' then ['\\', c] else [c]

makeDbConfigFromConf :: C.Config -> IO (Maybe DbConfig)
makeDbConfigFromConf conf = do
  dbConfName <- C.lookup conf "database.name" :: IO (Maybe String)
  dbConfUser <- C.lookup conf "database.user" :: IO (Maybe String)
  dbConfPassword <- C.lookup conf "database.password" :: IO (Maybe String)
  dbConfHost <- C.lookup conf "database.host" :: IO (Maybe String)
  dbConfPort <- C.lookup conf "database.port" :: IO (Maybe Int)
  confSsl <- C.lookup conf "database.sslmode" :: IO (Maybe String)
  envSsl <- lookupNonEmptyEnv "DB_SSLMODE"
  let ssl = case envSsl of
        Just s -> Just s
        Nothing -> confSsl
  return $
    DbConfig
      <$> dbConfName
      <*> dbConfUser
      <*> dbConfPassword
      <*> dbConfHost
      <*> dbConfPort
      <*> Just ssl

makeDbConfigFromEnv :: IO (Maybe DbConfig)
makeDbConfigFromEnv =
  lookupNonEmptyEnv "DB_HOST" >>= \case
    Nothing -> pure Nothing
    Just host -> do
      name <- fromMaybe "postgres" <$> lookupNonEmptyEnv "DB_NAME"
      user <- fromMaybe "postgres" <$> lookupNonEmptyEnv "DB_USER"
      password <- fromMaybe "" <$> lookupEnv "DB_PASSWORD"
      port <- fromMaybe 5432 . (>>= readMaybe) <$> lookupNonEmptyEnv "DB_PORT"
      ssl <- fromMaybe "require" <$> lookupNonEmptyEnv "DB_SSLMODE"
      pure . Just $
        DbConfig
          { dbName = name
          , dbUser = user
          , dbPassword = password
          , dbHost = host
          , dbPort = port
          , dbSslMode = Just ssl
          }

resolveConnString :: C.Config -> IO (Maybe Text)
resolveConnString conf =
  lookupNonEmptyEnv "DATABASE_URL" >>= \case
    Just url -> pure (Just (pack url))
    Nothing ->
      makeDbConfigFromEnv >>= \case
        Just envDb -> pure (Just (formatLibpqConnString envDb))
        Nothing -> fmap formatLibpqConnString <$> makeDbConfigFromConf conf

makeSessionConfig :: C.Config -> IO SessionConfig
makeSessionConfig conf = do
  confMinutes <- C.lookupDefault (60 :: Int) conf "session.ttl_minutes"
  confDays <- C.lookupDefault (30 :: Int) conf "session.remember_days"
  confSecure <- C.lookupDefault False conf "session.secure_cookie"
  minutes <- fromMaybe confMinutes . (>>= readMaybe) <$> lookupNonEmptyEnv "SESSION_TTL_MINUTES"
  days <- fromMaybe confDays . (>>= readMaybe) <$> lookupNonEmptyEnv "SESSION_REMEMBER_DAYS"
  secure <- fromMaybe confSecure . (>>= parseBool) <$> lookupNonEmptyEnv "SESSION_SECURE_COOKIE"
  pure
    SessionConfig
      { ttl = fromIntegral (minutes * 60)
      , rememberTtl = fromIntegral (days * 24 * 60 * 60)
      , secureCookie = secure
      }

main :: IO ()
main =
  getArgs >>= \case
    ["--openapi"] -> BL.putStrLn apiSpecJson
    ["user", "add", name] -> withPool $ \pool -> addUser pool (pack name)
    ["user", "password", name] -> withPool $ \pool -> changePassword pool (pack name)
    [] -> runServer
    _ ->
      die . unlines $
        [ "Usage:"
        , "  wanaka-personal-financial                         run the server"
        , "  wanaka-personal-financial --openapi               print the OpenAPI spec"
        , "  wanaka-personal-financial user add <username>     create a user (asks for the password)"
        , "  wanaka-personal-financial user password <username> change a user's password"
        ]

-- | Optional so containerized deployments can configure everything via env vars.
loadConfig :: IO C.Config
loadConfig = C.load [C.Optional "application.conf"]

{- | A hasql pool configured from DATABASE_URL, DB_* env vars, or application.conf.
Connections are opened lazily on first use, so the server starts without Postgres.
-}
acquirePool :: C.Config -> IO P.Pool
acquirePool loadedConf =
  resolveConnString loadedConf >>= \case
    Nothing ->
      die
        "Error loading configuration: set DATABASE_URL, DB_HOST/DB_USER/DB_PASSWORD/DB_NAME, or provide application.conf with database { name user password host port }"
    Just connString -> do
      confPoolSize <- C.lookupDefault (10 :: Int) loadedConf "database.pool_size"
      envPoolSize <- (>>= readMaybe) <$> lookupNonEmptyEnv "DB_POOL_SIZE"
      let poolSize = max 1 (fromMaybe confPoolSize envPoolSize)
          connSettings = Setting.connection (ConnSetting.string connString)
      P.acquire $
        PoolConfig.settings
          [ PoolConfig.size poolSize
          , PoolConfig.acquisitionTimeout 60
          , PoolConfig.agingTimeout 60
          , PoolConfig.idlenessTimeout 60
          , PoolConfig.staticConnectionSettings [connSettings]
          ]

withPool :: (P.Pool -> IO ()) -> IO ()
withPool action = do
  pool <- loadConfig >>= acquirePool
  action pool
  P.release pool

runServer :: IO ()
runServer = do
  loadedConf <- loadConfig
  pool <- acquirePool loadedConf
  sessionConf <- makeSessionConfig loadedConf
  confPort <- C.lookupDefault (4000 :: Int) loadedConf "server.port"
  confStaticDir <- C.lookup loadedConf "server.static_dir" :: IO (Maybe FilePath)
  -- PORT and STATIC_DIR override application.conf (e.g. Cloud Run sets PORT=8080)
  port <- fromMaybe confPort . (>>= readMaybe) <$> lookupNonEmptyEnv "PORT"
  envStaticDir <- lookupNonEmptyEnv "STATIC_DIR"
  let staticDir = case envStaticDir of
        Just d -> Just d
        Nothing -> confStaticDir
  putStrLn $
    "Starting wanaka-personal-financial-backend on port "
      ++ show port
      ++ maybe "" (\d -> " (serving SPA from " ++ d ++ ")") staticDir
  run port (appWithStatic staticDir sessionConf pool)

-- ------------------------------------------------------------- user admin

addUser :: P.Pool -> Text -> IO ()
addUser pool name = do
  password <- readNewPassword
  hash <- hashPassword password
  uid <- UUID.toText <$> nextRandom
  now <- getCurrentTime
  insertUser User{userId = uid, username = T.strip name, passwordHash = hash, status = "enabled", createdAt = now} pool >>= \case
    Left e
      | classifyDbError e == UniqueViolation -> die ("A user named " ++ T.unpack name ++ " already exists (usernames ignore case).")
      | otherwise -> die ("Could not create the user: " ++ show (classifyDbError e) ++ " (is the database reachable and db/schema.sql applied?)")
    Right () -> putStrLn ("Created user " ++ T.unpack name ++ " with id " ++ T.unpack uid)

changePassword :: P.Pool -> Text -> IO ()
changePassword pool name = do
  password <- readNewPassword
  hash <- hashPassword password
  setPasswordHash name hash pool >>= \case
    Left e -> die ("Could not change the password: " ++ show (classifyDbError e) ++ " (is the database reachable?)")
    Right [] -> die ("No user named " ++ T.unpack name)
    Right _ -> putStrLn ("Password changed for " ++ T.unpack name)

-- | From the terminal (asked twice, not echoed), or the first line of stdin when piped.
readNewPassword :: IO Text
readNewPassword = do
  tty <- hIsTerminalDevice stdin
  password <-
    if tty
      then do
        first <- prompt "Password: "
        second <- prompt "Repeat password: "
        if first == second then pure first else die "The passwords don't match."
      else TIO.getLine
  if T.length password < 8 then die "The password must have at least 8 characters." else pure password
 where
  prompt label = do
    putStr label >> hFlush stdout
    echo <- hGetEcho stdin
    line <- bracket_ (hSetEcho stdin False) (hSetEcho stdin echo) TIO.getLine
    hPutStrLn stderr ""
    pure line
