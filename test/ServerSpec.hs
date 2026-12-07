module ServerSpec (spec) where

import Control.Exception (bracket)
import Data.Aeson (Value (..), decode, object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (isJust)
import qualified Hasql.Connection.Setting as Setting
import qualified Hasql.Connection.Setting.Connection as ConnSetting
import qualified Hasql.Pool as P
import qualified Hasql.Pool.Config as PoolConfig
import Network.HTTP.Types
import Network.Wai (Application, Request (..), defaultRequest)
import Network.Wai.Test (SRequest (..), SResponse (..), request, runSession, setPath, srequest)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removePathForcibly)
import System.FilePath ((</>))
import Test.Hspec
import Web.Cookie (SetCookie (..), parseSetCookie, sameSiteLax)

import Server (appWithStaticWithoutLogging, appWithoutLogging)
import Session (SessionConfig (..))

withLazyPool :: (P.Pool -> IO a) -> IO a
withLazyPool =
  bracket acquire P.release
  where
    acquire =
      P.acquire $
        PoolConfig.settings
          [ PoolConfig.size 1,
            PoolConfig.acquisitionTimeout 1,
            PoolConfig.staticConnectionSettings
              [Setting.connection (ConnSetting.string "host='127.0.0.1' port='1' dbname='unused'")]
          ]

mkReq :: Method -> BS.ByteString -> [Header] -> Request
mkReq m path hdrs =
  setPath (defaultRequest {requestMethod = m, requestHeaders = hdrs}) path

send :: Application -> Method -> BS.ByteString -> [Header] -> BL.ByteString -> IO SResponse
send waiApp m path hdrs body =
  runSession (srequest (SRequest (mkReq m path hdrs) body)) waiApp

getReq :: Application -> BS.ByteString -> [Header] -> IO SResponse
getReq waiApp path hdrs =
  runSession (request (mkReq methodGet path hdrs)) waiApp

spec :: Spec
spec = around withLazyPool $ describe "Server WAI application" $ do
  let cfg = SessionConfig {ttl = 3600, rememberTtl = 30 * 86400, secureCookie = False}
      secureCfg = cfg {secureCookie = True}

  describe "public endpoints" $ do
    it "GET /api/health returns 200 {\"status\":\"ok\"}" $ \pool -> do
      res <- getReq (appWithoutLogging cfg pool) "/api/health" []
      simpleStatus res `shouldBe` status200
      decode (simpleBody res) `shouldBe` Just (object ["status" .= ("ok" :: String)] :: Value)

    it "GET /api/openapi.json returns 200 with a valid JSON OpenAPI spec" $ \pool -> do
      res <- getReq (appWithoutLogging cfg pool) "/api/openapi.json" []
      simpleStatus res `shouldBe` status200
      (decode (simpleBody res) :: Maybe Value) `shouldSatisfy` isJust

    it "POST /api/auth/logout without a cookie returns 200 {ok:true} and clears wanaka_session" $ \pool -> do
      res <- send (appWithoutLogging secureCfg pool) methodPost "/api/auth/logout" [] ""
      simpleStatus res `shouldBe` status200
      decode (simpleBody res) `shouldBe` Just (object ["ok" .= True] :: Value)
      case lookup "Set-Cookie" (simpleHeaders res) of
        Nothing -> expectationFailure "expected Set-Cookie header"
        Just raw -> do
          let sc = parseSetCookie raw
          setCookieName sc `shouldBe` "wanaka_session"
          setCookieValue sc `shouldBe` ""
          setCookieMaxAge sc `shouldBe` Just 0
          setCookiePath sc `shouldBe` Just "/"
          setCookieHttpOnly sc `shouldBe` True
          setCookieSameSite sc `shouldBe` Just sameSiteLax
          setCookieSecure sc `shouldBe` True

  describe "error formatters and jsonErrorMiddleware" $ do
    it "returns 404 ROUTE_NOT_FOUND JSON envelope for unknown paths" $ \pool -> do
      res <- getReq (appWithoutLogging cfg pool) "/api/no-such-route" []
      simpleStatus res `shouldBe` status404
      lookup hContentType (simpleHeaders res) `shouldBe` Just "application/json;charset=utf-8"
      decode (simpleBody res)
        `shouldBe` Just
          ( object
              [ "errorCode" .= ("ROUTE_NOT_FOUND" :: String),
                "errorMessage" .= ("The requested endpoint does not exist." :: String),
                "errorDetails" .= Null
              ] ::
              Value
          )

    it "returns 405 METHOD_NOT_ALLOWED JSON envelope for wrong HTTP method" $ \pool -> do
      res <- send (appWithoutLogging cfg pool) methodDelete "/api/health" [] ""
      simpleStatus res `shouldBe` status405
      lookup hContentType (simpleHeaders res) `shouldBe` Just "application/json;charset=utf-8"
      decode (simpleBody res)
        `shouldBe` Just
          ( object
              [ "errorCode" .= ("METHOD_NOT_ALLOWED" :: String),
                "errorMessage" .= ("Method Not Allowed" :: String),
                "errorDetails" .= Null
              ] ::
              Value
          )

    it "returns 400 INVALID_REQUEST_BODY for malformed JSON on POST /api/auth/login" $ \pool -> do
      res <- send (appWithoutLogging cfg pool) methodPost "/api/auth/login" [(hContentType, "application/json")] "{bad"
      simpleStatus res `shouldBe` status400
      lookup hContentType (simpleHeaders res) `shouldBe` Just "application/json;charset=utf-8"
      case decode (simpleBody res) of
        Just (Object o) -> do
          KM.lookup "errorCode" o `shouldBe` Just (String "INVALID_REQUEST_BODY")
          KM.lookup "errorDetails" o `shouldSatisfy` isJust
        _ -> expectationFailure "expected JSON ApiError object"

    it "returns 415 UNSUPPORTED_MEDIA_TYPE JSON envelope when Content-Type is not JSON" $ \pool -> do
      res <- send (appWithoutLogging cfg pool) methodPost "/api/auth/login" [(hContentType, "text/plain")] "hi"
      simpleStatus res `shouldBe` status415
      lookup hContentType (simpleHeaders res) `shouldBe` Just "application/json;charset=utf-8"
      decode (simpleBody res)
        `shouldBe` Just
          ( object
              [ "errorCode" .= ("UNSUPPORTED_MEDIA_TYPE" :: String),
                "errorMessage" .= ("Unsupported Media Type" :: String),
                "errorDetails" .= Null
              ] ::
              Value
          )

  describe "auth validation and SessionAuth protection (without DB)" $ do
    it "returns 401 INVALID_CREDENTIALS when username/email are blank or password is empty" $ \pool -> do
      let app' = appWithoutLogging cfg pool
          hdrs = [(hContentType, "application/json")]
      r1 <- send app' methodPost "/api/auth/login" hdrs "{\"username\":\"   \",\"password\":\"secret\"}"
      r2 <- send app' methodPost "/api/auth/login" hdrs "{\"username\":\"alice\",\"password\":\"\"}"
      r3 <- send app' methodPost "/api/auth/login" hdrs "{\"password\":\"secret\"}"
      mapM_
        ( \r -> do
            simpleStatus r `shouldBe` status401
            decode (simpleBody r)
              `shouldBe` Just
                ( object
                    [ "errorCode" .= ("INVALID_CREDENTIALS" :: String),
                      "errorMessage" .= ("Username or password is incorrect." :: String),
                      "errorDetails" .= Null
                    ] ::
                    Value
                )
        )
        [r1, r2, r3]

    it "rejects every protected endpoint with 401 UNAUTHORIZED when session cookie is missing or empty" $ \pool -> do
      let app' = appWithoutLogging cfg pool
          protectedPaths =
            [ "/api/auth/me",
              "/api/profile",
              "/api/assets",
              "/api/expenses",
              "/api/preferences",
              "/api/valuations",
              "/api/fx/rates",
              "/api/net-worth",
              "/api/investor-profile",
              "/api/stores",
              "/api/products",
              "/api/shopping-lists",
              "/api/nudges",
              "/api/nudges/history"
            ]
          expectedBody =
            Just
              ( object
                  [ "errorCode" .= ("UNAUTHORIZED" :: String),
                    "errorMessage" .= ("Sign in to continue." :: String),
                    "errorDetails" .= Null
                  ] ::
                  Value
              )
      mapM_
        ( \p -> do
            rMissing <- getReq app' p []
            simpleStatus rMissing `shouldBe` status401
            decode (simpleBody rMissing) `shouldBe` expectedBody

            rEmpty <- getReq app' p [(hCookie, "wanaka_session=")]
            simpleStatus rEmpty `shouldBe` status401
            decode (simpleBody rEmpty) `shouldBe` expectedBody
        )
        protectedPaths

  describe "static SPA serving (when STATIC_DIR is configured)" $ do
    let withStaticDir :: (FilePath -> IO a) -> IO a
        withStaticDir = bracket create removePathForcibly
          where
            create = do
              tmp <- getTemporaryDirectory
              let dir = tmp </> "wpf-static-spa-test"
              removePathForcibly dir
              createDirectoryIfMissing True (dir </> "assets")
              writeFile (dir </> "index.html") "<!doctype html><html><body>SPA</body></html>"
              writeFile (dir </> "favicon.svg") "<svg/>"
              writeFile (dir </> "assets" </> "index-abc.js") "console.log('ok')"
              pure dir

    it "serves static assets, falls back to index.html for SPA routes, and keeps /api routed to Servant" $ \pool ->
      withStaticDir $ \dir -> do
        let app' = appWithStaticWithoutLogging (Just dir) cfg pool

        rRoot <- getReq app' "/" []
        simpleStatus rRoot `shouldBe` status200
        lookup hContentType (simpleHeaders rRoot) `shouldBe` Just "text/html; charset=utf-8"
        lookup hCacheControl (simpleHeaders rRoot) `shouldBe` Just "no-cache"
        simpleBody rRoot `shouldBe` "<!doctype html><html><body>SPA</body></html>"

        rJs <- getReq app' "/assets/index-abc.js" []
        simpleStatus rJs `shouldBe` status200
        lookup hContentType (simpleHeaders rJs) `shouldBe` Just "text/javascript; charset=utf-8"
        lookup hCacheControl (simpleHeaders rJs) `shouldBe` Just "public, max-age=31536000, immutable"
        simpleBody rJs `shouldBe` "console.log('ok')"

        rFavicon <- getReq app' "/favicon.svg" []
        simpleStatus rFavicon `shouldBe` status200
        lookup hContentType (simpleHeaders rFavicon) `shouldBe` Just "image/svg+xml"
        lookup hCacheControl (simpleHeaders rFavicon) `shouldBe` Just "no-cache"

        -- SPA routes including /assets and /assets/:id fall back to index.html
        mapM_
          ( \p -> do
              r <- getReq app' p []
              simpleStatus r `shouldBe` status200
              lookup hContentType (simpleHeaders r) `shouldBe` Just "text/html; charset=utf-8"
              simpleBody r `shouldBe` "<!doctype html><html><body>SPA</body></html>"
          )
          ["/expenses", "/assets", "/assets/550e8400-e29b-41d4-a716-446655440000", "/investor-profile"]

        -- Missing asset files return 404 rather than HTML
        rMissingAsset <- getReq app' "/assets/missing.js" []
        simpleStatus rMissingAsset `shouldBe` status404

        -- Path traversal is rejected
        rTraversal <- getReq app' "/../etc/passwd" []
        simpleStatus rTraversal `shouldBe` status404

        -- /api endpoints continue to hit Servant and JSON errors
        rHealth <- getReq app' "/api/health" []
        simpleStatus rHealth `shouldBe` status200
        decode (simpleBody rHealth) `shouldBe` Just (object ["status" .= ("ok" :: String)] :: Value)

        rApi404 <- getReq app' "/api/no-such-route" []
        simpleStatus rApi404 `shouldBe` status404
        lookup hContentType (simpleHeaders rApi404) `shouldBe` Just "application/json;charset=utf-8"
