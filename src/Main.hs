module Main where

import Control.Exception (bracket_)
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Configurator as C
import qualified Data.Configurator.Types as C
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
import Server (app)
import Session (SessionConfig (..))
import Tables (User (..))
import UserRepo (insertUser, setPasswordHash)

data DbConfig = DbConfig
  { dbName :: String,
    dbUser :: String,
    dbPassword :: String,
    dbHost :: String,
    dbPort :: Int
  }

makeDbConfig :: C.Config -> IO (Maybe DbConfig)
makeDbConfig conf = do
  dbConfname <- C.lookup conf "database.name" :: IO (Maybe String)
  dbConfUser <- C.lookup conf "database.user" :: IO (Maybe String)
  dbConfPassword <- C.lookup conf "database.password" :: IO (Maybe String)
  dbConfHost <- C.lookup conf "database.host" :: IO (Maybe String)
  dbConfPort <- C.lookup conf "database.port" :: IO (Maybe Int)
  return $
    DbConfig
      <$> dbConfname
      <*> dbConfUser
      <*> dbConfPassword
      <*> dbConfHost
      <*> dbConfPort

makeSessionConfig :: C.Config -> IO SessionConfig
makeSessionConfig conf = do
  minutes <- C.lookupDefault (60 :: Int) conf "session.ttl_minutes"
  days <- C.lookupDefault (30 :: Int) conf "session.remember_days"
  secure <- C.lookupDefault False conf "session.secure_cookie"
  pure
    SessionConfig
      { ttl = fromIntegral (minutes * 60),
        rememberTtl = fromIntegral (days * 24 * 60 * 60),
        secureCookie = secure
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
        [ "Usage:",
          "  wanaka-personal-financial-backend                         run the server",
          "  wanaka-personal-financial-backend --openapi               print the OpenAPI spec",
          "  wanaka-personal-financial-backend user add <username>     create a user (asks for the password)",
          "  wanaka-personal-financial-backend user password <username> change a user's password"
        ]

loadConfig :: IO C.Config
loadConfig = C.load [C.Required "application.conf"]

-- | A hasql pool for application.conf's database. Connections are opened
-- lazily on first use, so the server starts without Postgres.
acquirePool :: C.Config -> IO P.Pool
acquirePool loadedConf =
  makeDbConfig loadedConf >>= \case
    Nothing -> die "Error loading configuration: application.conf needs database { name user password host port }"
    Just conf -> do
      -- libpq keyword/value string; values are quoted so an empty password parses
      let kv k v = k ++ "='" ++ concatMap esc v ++ "'"
          esc c = if c == '\\' || c == '\'' then ['\\', c] else [c]
          connString =
            pack $
              unwords
                [ kv "host" (dbHost conf),
                  kv "port" (show (dbPort conf)),
                  kv "user" (dbUser conf),
                  kv "password" (dbPassword conf),
                  kv "dbname" (dbName conf)
                ]
          connSettings = Setting.connection (ConnSetting.string connString)
      P.acquire $
        PoolConfig.settings
          [ PoolConfig.size 10,
            PoolConfig.acquisitionTimeout 60,
            PoolConfig.agingTimeout 60,
            PoolConfig.idlenessTimeout 60,
            PoolConfig.staticConnectionSettings [connSettings]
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
  -- PORT overrides server.port (e.g. a second instance for tests)
  port <- maybe confPort id . (>>= readMaybe) <$> lookupEnv "PORT"
  putStrLn ("Starting wanaka-personal-financial-backend on port " ++ show port)
  run port (app sessionConf pool)

-- ------------------------------------------------------------- user admin

addUser :: P.Pool -> Text -> IO ()
addUser pool name = do
  password <- readNewPassword
  hash <- hashPassword password
  uid <- UUID.toText <$> nextRandom
  now <- getCurrentTime
  insertUser User {userId = uid, username = T.strip name, passwordHash = hash, status = "enabled", createdAt = now} pool >>= \case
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
