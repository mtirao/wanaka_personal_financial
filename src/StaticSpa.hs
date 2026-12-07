-- | Optional static file + SPA fallback middleware for serving the built
-- React frontend from the same origin as the @/api@ endpoints.
module StaticSpa (spaMiddleware) where

import Data.ByteString (ByteString)
import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Types (Header, hCacheControl, hContentType, methodGet, methodHead, status200, status404)
import Network.Wai (Application, Middleware, Request (..), Response, ResponseReceived, responseFile, responseLBS)
import System.Directory (doesFileExist)
import System.FilePath (takeExtension, (</>))

-- | When given @Just staticDir@, serves built frontend files for non-@/api@
-- GET/HEAD requests and falls back to @index.html@ for client-side routes.
-- When @Nothing@, behaves as the identity middleware (dev mode).
spaMiddleware :: Maybe FilePath -> Middleware
spaMiddleware Nothing innerApp = innerApp
spaMiddleware (Just staticDir) innerApp = \req respond ->
  case pathInfo req of
    ("api" : _) -> innerApp req respond
    segs
      | requestMethod req /= methodGet && requestMethod req /= methodHead ->
          innerApp req respond
      | otherwise ->
          serveSpa staticDir (filter (not . T.null) segs) req respond innerApp

serveSpa ::
  FilePath ->
  [Text] ->
  Request ->
  (Response -> IO ResponseReceived) ->
  Application ->
  IO ResponseReceived
serveSpa staticDir segs req respond innerApp
  | not (all isSafeSegment segs) = respond notFoundResponse
  | null segs = serveIndex staticDir req respond innerApp
  | otherwise = do
      let candidate = foldl (</>) staticDir (map T.unpack segs)
      exists <- doesFileExist candidate
      if exists
        then respond $ responseFile status200 (assetHeaders segs candidate) candidate Nothing
        else
          -- Missing static assets (e.g. a stale JS chunk) return 404 rather than index.html;
          -- extensionless paths (e.g. /assets, /assets/<uuid>, /expenses) are SPA routes.
          if not (null (takeExtension (T.unpack (last segs))))
            then respond notFoundResponse
            else serveIndex staticDir req respond innerApp

serveIndex ::
  FilePath ->
  Request ->
  (Response -> IO ResponseReceived) ->
  Application ->
  IO ResponseReceived
serveIndex staticDir req respond innerApp = do
  let indexPath = staticDir </> "index.html"
  exists <- doesFileExist indexPath
  if exists
    then respond $ responseFile status200 indexHeaders indexPath Nothing
    else innerApp req respond

isSafeSegment :: Text -> Bool
isSafeSegment seg =
  not (T.null seg)
    && seg /= "."
    && seg /= ".."
    && T.all (\c -> c /= '/' && c /= '\\' && c /= '\0') seg

assetHeaders :: [Text] -> FilePath -> [Header]
assetHeaders segs path =
  [ (hContentType, mimeType path),
    (hCacheControl, cacheHeader)
  ]
  where
    cacheHeader = case segs of
      ("assets" : _ : _) -> "public, max-age=31536000, immutable"
      _ -> "no-cache"

indexHeaders :: [Header]
indexHeaders =
  [ (hContentType, "text/html; charset=utf-8"),
    (hCacheControl, "no-cache")
  ]

notFoundResponse :: Response
notFoundResponse =
  responseLBS status404 [(hContentType, "text/plain; charset=utf-8")] "Not Found"

mimeType :: FilePath -> ByteString
mimeType path = case map toLower (takeExtension path) of
  ".html" -> "text/html; charset=utf-8"
  ".js" -> "text/javascript; charset=utf-8"
  ".mjs" -> "text/javascript; charset=utf-8"
  ".css" -> "text/css; charset=utf-8"
  ".json" -> "application/json; charset=utf-8"
  ".webmanifest" -> "application/manifest+json; charset=utf-8"
  ".svg" -> "image/svg+xml"
  ".png" -> "image/png"
  ".jpg" -> "image/jpeg"
  ".jpeg" -> "image/jpeg"
  ".webp" -> "image/webp"
  ".ico" -> "image/x-icon"
  ".woff2" -> "font/woff2"
  ".woff" -> "font/woff"
  ".txt" -> "text/plain; charset=utf-8"
  ".map" -> "application/json; charset=utf-8"
  _ -> "application/octet-stream"
