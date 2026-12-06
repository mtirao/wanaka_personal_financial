-- | Password hashing (bcrypt, via crypton). Hashes are standard @$2b$@ strings,
-- so hashes made by pgcrypto's @crypt(pw, gen_salt('bf'))@ (@$2a$@) verify too.
module Password (hashPassword, verifyPassword, burnVerification) where

import qualified Crypto.KDF.BCrypt as BCrypt
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)

-- | Cost 12: ~250 ms per check on a laptop, slow enough for offline guessing.
cost :: Int
cost = 12

hashPassword :: Text -> IO Text
hashPassword password = decodeUtf8 <$> (BCrypt.hashPassword cost (encodeUtf8 password) :: IO ByteString)

-- | False for a wrong password or a malformed hash.
verifyPassword :: Text -> Text -> Bool
verifyPassword password hash = BCrypt.validatePassword (encodeUtf8 password) (encodeUtf8 hash)

-- | Spend the same time as a real check when the username doesn't exist, so
-- response times don't reveal which usernames are registered.
burnVerification :: Text -> Bool
burnVerification password = verifyPassword password dummyHash
  where
    -- bcrypt (cost 12) of a random string nobody knows
    dummyHash = "$2a$12$5WS/qUpuVOmGhr1a8b3BweAA0j6vLliLYgi.WpCVE1zsRjocWJPiS"
