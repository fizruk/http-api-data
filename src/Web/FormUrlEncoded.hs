-- |
-- Convert records to and from @application/x-www-form-urlencoded@ data.
-- The same functions work for query strings in this format, without the
-- leading @?@.
module Web.FormUrlEncoded (
  -- * Records as query parameters
  -- $query

  -- * Classes
  ToForm (..),
  FromForm (..),

  -- ** Keys for 'Form' entries
  ToFormKey(..),
  FromFormKey(..),

  -- * 'Form' type
  Form(..),

  -- * Encoding and decoding @'Form'@s
  urlEncodeAsForm,
  urlEncodeAsFormStable,
  urlDecodeAsForm,

  urlEncodeForm,
  urlEncodeFormStable,
  urlDecodeForm,

  -- * 'Generic's
  genericToForm,
  genericFromForm,

  -- ** Encoding options
  FormOptions(..),
  defaultFormOptions,

  -- * Helpers
  toListStable,
  toEntriesByKey,
  toEntriesByKeyStable,
  fromEntriesByKey,

  lookupAll,
  lookupMaybe,
  lookupUnique,

  parseAll,
  parseMaybe,
  parseUnique,

  urlEncodeParams,
  urlDecodeParams,
) where

import           Web.Internal.FormUrlEncoded

-- $query
--
-- Use 'ToForm' and 'FromForm' for a record that spans several query
-- parameters. By default, each field name becomes a key. Here we strip
-- the @arg@ prefix and convert the rest of each name to lower case.
--
-- >>> :set -XDeriveGeneric -XOverloadedStrings
-- >>> import Data.Char (toLower)
-- >>> import Data.Text (Text)
-- >>> import GHC.Generics (Generic)
-- >>> data Args = Args { argLimit :: Int, argOffset :: Int, argSearch :: Text } deriving (Generic, Show)
-- >>> let options = defaultFormOptions { fieldLabelModifier = map toLower . drop 3 }
-- >>> instance ToForm Args where toForm = genericToForm options
-- >>> instance FromForm Args where fromForm = genericFromForm options
-- >>> urlEncodeAsFormStable (Args 10 0 "red fox")
-- "limit=10&offset=0&search=red%20fox"
-- >>> urlDecodeAsForm "limit=10&offset=0&search=red%20fox" :: Either Text Args
-- Right (Args {argLimit = 10, argOffset = 0, argSearch = "red fox"})
--
-- If a framework accepts decoded key-value pairs, use 'toListStable'
-- on the result of 'toForm' to avoid encoding the values twice.
