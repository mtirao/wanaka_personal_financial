-- | Shared JSON / OpenAPI options. Records use @key@ for their identifier
-- (a field named @id@ would shadow Prelude's), serialized as @"id"@.
module JsonOptions (jsonOptions, schemaOptions, renameKey) where

import Data.Aeson (Options (..), defaultOptions)
import qualified Data.OpenApi as OA

renameKey :: String -> String
renameKey "key" = "id"
renameKey field = field

jsonOptions :: Options
jsonOptions = defaultOptions {fieldLabelModifier = renameKey}

schemaOptions :: OA.SchemaOptions
schemaOptions = OA.defaultSchemaOptions {OA.fieldLabelModifier = renameKey}
