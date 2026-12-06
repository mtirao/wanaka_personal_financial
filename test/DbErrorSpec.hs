module DbErrorSpec (spec) where

import Data.Aeson (Value (..), decode, object, (.=))
import Data.ByteString (ByteString)
import qualified Hasql.Pool as P
import qualified Hasql.Session as S
import Servant (Handler, ServerError (..), runHandler)
import Test.Hspec

import DbError (DbFailure (..), classifyDbError, dbFailure)
import DbRun (runDb, runDbUnique)

mkQuerySqlState :: ByteString -> P.UsageError
mkQuerySqlState code =
  P.SessionUsageError
    (S.QueryError "" [] (S.ResultError (S.ServerError code "db detail" Nothing Nothing Nothing)))

mkPipelineSqlState :: ByteString -> P.UsageError
mkPipelineSqlState code =
  P.SessionUsageError
    (S.PipelineError (S.ResultError (S.ServerError code "pipeline detail" Nothing Nothing Nothing)))

spec :: Spec
spec = describe "DbError and DbRun" $ do
  describe "classifyDbError" $ do
    it "maps SQLSTATE 23505 to UniqueViolation (QueryError and PipelineError)" $ do
      classifyDbError (mkQuerySqlState "23505") `shouldBe` UniqueViolation
      classifyDbError (mkPipelineSqlState "23505") `shouldBe` UniqueViolation

    it "maps SQLSTATE 23503 to ForeignKeyViolation" $ do
      classifyDbError (mkQuerySqlState "23503") `shouldBe` ForeignKeyViolation

    it "maps SQLSTATE 23502 and 23514 to ConstraintViolation" $ do
      classifyDbError (mkQuerySqlState "23502") `shouldBe` ConstraintViolation
      classifyDbError (mkQuerySqlState "23514") `shouldBe` ConstraintViolation

    it "maps other SQLSTATEs, non-ServerError ResultErrors, and pool errors to OtherDbError" $ do
      classifyDbError (mkQuerySqlState "42P01") `shouldBe` OtherDbError
      classifyDbError (P.SessionUsageError (S.QueryError "" [] (S.ResultError (S.UnexpectedAmountOfRows 2))))
        `shouldBe` OtherDbError
      classifyDbError P.AcquisitionTimeoutUsageError `shouldBe` OtherDbError
      classifyDbError (P.ConnectionUsageError (Just "connection refused")) `shouldBe` OtherDbError

  describe "dbFailure" $ do
    it "turns UniqueViolation into 409 <ENTITY>_ALREADY_EXISTS" $ do
      res <- runHandler (dbFailure "PROFILE" (mkQuerySqlState "23505") :: Handler ())
      case res of
        Right () -> expectationFailure "expected 409"
        Left e -> do
          errHTTPCode e `shouldBe` 409
          decode (errBody e)
            `shouldBe` Just
              ( object
                  [ "errorCode" .= ("PROFILE_ALREADY_EXISTS" :: String),
                    "errorMessage" .= ("A record with the same key already exists." :: String),
                    "errorDetails" .= Null
                  ] ::
                  Value
              )

    it "turns ForeignKeyViolation into 422 INVALID_REFERENCE" $ do
      res <- runHandler (dbFailure "ASSET" (mkQuerySqlState "23503") :: Handler ())
      case res of
        Right () -> expectationFailure "expected 422"
        Left e -> do
          errHTTPCode e `shouldBe` 422
          decode (errBody e)
            `shouldBe` Just
              ( object
                  [ "errorCode" .= ("INVALID_REFERENCE" :: String),
                    "errorMessage" .= ("The request references a record that does not exist." :: String),
                    "errorDetails" .= Null
                  ] ::
                  Value
              )

    it "turns ConstraintViolation into 422 CONSTRAINT_VIOLATION" $ do
      res <- runHandler (dbFailure "EXPENSE" (mkQuerySqlState "23514") :: Handler ())
      case res of
        Right () -> expectationFailure "expected 422"
        Left e -> do
          errHTTPCode e `shouldBe` 422
          decode (errBody e)
            `shouldBe` Just
              ( object
                  [ "errorCode" .= ("CONSTRAINT_VIOLATION" :: String),
                    "errorMessage" .= ("The request violates a data constraint." :: String),
                    "errorDetails" .= Null
                  ] ::
                  Value
              )

    it "turns OtherDbError into generic 500 INTERNAL_ERROR without leaking DB details" $ do
      res <- runHandler (dbFailure "ASSET" P.AcquisitionTimeoutUsageError :: Handler ())
      case res of
        Right () -> expectationFailure "expected 500"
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

  describe "runDb and runDbUnique" $ do
    it "returns the value on Right" $ do
      r1 <- runHandler (runDb "ASSET" (pure (Right (42 :: Int))))
      r2 <- runHandler (runDbUnique "VALUATION" "CUSTOM_DUP" "dup" (pure (Right (99 :: Int))))
      r1 `shouldBe` Right 42
      r2 `shouldBe` Right 99

    it "uses custom 409 code and message on UniqueViolation in runDbUnique" $ do
      res <- runHandler (runDbUnique "VALUATION" "VALUATION_ALREADY_EXISTS" "Already recorded" (pure (Left (mkQuerySqlState "23505"))) :: Handler ())
      case res of
        Right () -> expectationFailure "expected 409"
        Left e -> do
          errHTTPCode e `shouldBe` 409
          decode (errBody e)
            `shouldBe` Just
              ( object
                  [ "errorCode" .= ("VALUATION_ALREADY_EXISTS" :: String),
                    "errorMessage" .= ("Already recorded" :: String),
                    "errorDetails" .= Null
                  ] ::
                  Value
              )

    it "falls back to dbFailure for non-unique errors in runDbUnique" $ do
      res <- runHandler (runDbUnique "VALUATION" "VALUATION_ALREADY_EXISTS" "Already recorded" (pure (Left (mkQuerySqlState "23503"))) :: Handler ())
      case res of
        Right () -> expectationFailure "expected 422"
        Left e -> errHTTPCode e `shouldBe` 422
