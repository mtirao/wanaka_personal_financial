module ApiErrorSpec (spec) where

import Data.Aeson (Value (..), decode, object, toJSON, (.=))
import qualified Data.ByteString.Char8 as BS8
import Network.HTTP.Types
import Network.Wai (Application, defaultRequest, responseLBS)
import Network.Wai.Test (SResponse (..), request, runSession)
import Servant (ErrorFormatters (..), Handler, ServerError (..), err400, err404, runHandler)
import Test.Hspec

import ApiError

spec :: Spec
spec = describe "ApiError" $ do
  describe "ToJSON" $ do
    it "always emits errorCode, errorMessage, and errorDetails (null when absent)" $ do
      toJSON (ApiError "NOT_FOUND" "Missing" Nothing)
        `shouldBe` object
          [ "errorCode" .= ("NOT_FOUND" :: String),
            "errorMessage" .= ("Missing" :: String),
            "errorDetails" .= Null
          ]
      toJSON (ApiError "VALIDATION_FAILED" "Bad" (Just (object ["x" .= (1 :: Int)])))
        `shouldBe` object
          [ "errorCode" .= ("VALIDATION_FAILED" :: String),
            "errorMessage" .= ("Bad" :: String),
            "errorDetails" .= object ["x" .= (1 :: Int)]
          ]

  describe "apiError and apiErrorWithDetails" $ do
    it "encodes the JSON body, replaces Content-Type, and preserves other headers" $ do
      let base = err400 {errHeaders = [(hContentType, "text/plain"), ("X-Custom", "keep")]}
          err = apiError base "BAD_INPUT" "Invalid value"
      errHTTPCode err `shouldBe` 400
      lookup hContentType (errHeaders err) `shouldBe` Just "application/json;charset=utf-8"
      lookup "X-Custom" (errHeaders err) `shouldBe` Just "keep"
      length (filter ((== hContentType) . fst) (errHeaders err)) `shouldBe` 1
      decode (errBody err)
        `shouldBe` Just
          ( object
              [ "errorCode" .= ("BAD_INPUT" :: String),
                "errorMessage" .= ("Invalid value" :: String),
                "errorDetails" .= Null
              ] ::
              Value
          )

  describe "throwApiError and internalError" $ do
    it "throws the formatted ServerError inside Handler" $ do
      res <- runHandler (throwApiError err404 "ASSET_NOT_FOUND" "Nope" :: Handler ())
      case res of
        Right () -> expectationFailure "expected Left"
        Left e -> do
          errHTTPCode e `shouldBe` 404
          decode (errBody e)
            `shouldBe` Just
              ( object
                  [ "errorCode" .= ("ASSET_NOT_FOUND" :: String),
                    "errorMessage" .= ("Nope" :: String),
                    "errorDetails" .= Null
                  ] ::
                  Value
              )

    it "throws generic 500 INTERNAL_ERROR from internalError" $ do
      res <- runHandler (internalError :: Handler ())
      case res of
        Right () -> expectationFailure "expected Left"
        Left e -> do
          errHTTPCode e `shouldBe` 500
          decode (errBody e)
            `shouldBe` Just
              ( object
                  [ "errorCode" .= ("INTERNAL_ERROR" :: String),
                    "errorMessage" .= ("An unexpected error occurred." :: String),
                    "errorDetails" .= Null
                  ] ::
                  Value
              )

  describe "errorFormatters" $ do
    it "formats body, url, header, and not-found parse errors into ApiError envelopes" $ do
      let bodyErr = bodyParserErrorFormatter errorFormatters undefined defaultRequest "bad json"
          urlErr = urlParseErrorFormatter errorFormatters undefined defaultRequest "bad uuid"
          hdrErr = headerParseErrorFormatter errorFormatters undefined defaultRequest "bad hdr"
          nfErr = notFoundErrorFormatter errorFormatters defaultRequest

      errHTTPCode bodyErr `shouldBe` 400
      decode (errBody bodyErr)
        `shouldBe` Just
          ( object
              [ "errorCode" .= ("INVALID_REQUEST_BODY" :: String),
                "errorMessage" .= ("The request body could not be parsed." :: String),
                "errorDetails" .= object ["reason" .= ("bad json" :: String)]
              ] ::
              Value
          )

      errHTTPCode urlErr `shouldBe` 400
      decode (errBody urlErr)
        `shouldBe` Just
          ( object
              [ "errorCode" .= ("INVALID_PATH_PARAMETER" :: String),
                "errorMessage" .= ("A path or query parameter is invalid." :: String),
                "errorDetails" .= object ["reason" .= ("bad uuid" :: String)]
              ] ::
              Value
          )

      errHTTPCode hdrErr `shouldBe` 400
      decode (errBody hdrErr)
        `shouldBe` Just
          ( object
              [ "errorCode" .= ("INVALID_HEADER" :: String),
                "errorMessage" .= ("A request header is invalid." :: String),
                "errorDetails" .= object ["reason" .= ("bad hdr" :: String)]
              ] ::
              Value
          )

      errHTTPCode nfErr `shouldBe` 404
      decode (errBody nfErr)
        `shouldBe` Just
          ( object
              [ "errorCode" .= ("ROUTE_NOT_FOUND" :: String),
                "errorMessage" .= ("The requested endpoint does not exist." :: String),
                "errorDetails" .= Null
              ] ::
              Value
          )

  describe "jsonErrorMiddleware" $ do
    let runWith :: Application -> IO SResponse
        runWith rawApp = runSession (request defaultRequest) (jsonErrorMiddleware rawApp)

    it "passes 2xx non-JSON responses through unchanged" $ do
      res <- runWith (\_ respond -> respond (responseLBS status200 [(hContentType, "text/plain")] "ok"))
      simpleStatus res `shouldBe` status200
      simpleBody res `shouldBe` "ok"

    it "passes 4xx/5xx responses that are already JSON through unchanged" $ do
      let body = "{\"errorCode\":\"CUSTOM\",\"errorMessage\":\"mine\",\"errorDetails\":null}"
      res <- runWith (\_ respond -> respond (responseLBS status409 [(hContentType, "application/json;charset=utf-8")] body))
      simpleStatus res `shouldBe` status409
      simpleBody res `shouldBe` body

    it "rewrites plain-text 4xx/5xx errors to the JSON ApiError envelope with mapped codes" $ do
      let cases =
            [ (status400, "BAD_REQUEST"),
              (status401, "UNAUTHORIZED"),
              (status403, "FORBIDDEN"),
              (status404, "NOT_FOUND"),
              (status405, "METHOD_NOT_ALLOWED"),
              (status406, "NOT_ACCEPTABLE"),
              (status409, "CONFLICT"),
              (status415, "UNSUPPORTED_MEDIA_TYPE"),
              (status422, "UNPROCESSABLE_ENTITY"),
              (status500, "INTERNAL_ERROR"),
              (status503, "SERVICE_UNAVAILABLE"),
              (status418, "HTTP_418")
            ]
      mapM_
        ( \(st, expectedCode) -> do
            res <- runWith (\_ respond -> respond (responseLBS st [(hContentType, "text/plain")] "raw"))
            simpleStatus res `shouldBe` st
            lookup hContentType (simpleHeaders res) `shouldBe` Just "application/json;charset=utf-8"
            decode (simpleBody res)
              `shouldBe` Just
                ( object
                    [ "errorCode" .= (expectedCode :: String),
                      "errorMessage" .= BS8.unpack (statusMessage st),
                      "errorDetails" .= Null
                    ] ::
                    Value
                )
        )
        cases
