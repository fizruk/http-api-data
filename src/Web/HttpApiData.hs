-- |
-- Convert Haskell values to and from HTTP API data
-- such as URL pieces, headers and query parameters.
module Web.HttpApiData (
  -- * Examples
  -- $examples

  -- * Classes
  ToHttpApiData (..),
  FromHttpApiData (..),

  -- * @'Maybe'@ parsers
  parseUrlPieceMaybe,
  parseHeaderMaybe,
  parseQueryParamMaybe,

  -- * Prefix parsers
  parseUrlPieceWithPrefix,
  parseHeaderWithPrefix,
  parseQueryParamWithPrefix,

  -- * Multiple URL pieces
  toUrlPieces,
  parseUrlPieces,

  -- * Multiple query params
  toQueryParams,
  parseQueryParams,

  -- * Parsers for @'Bounded'@ @'Enum'@s
  parseBoundedUrlPiece,
  parseBoundedQueryParam,
  parseBoundedHeader,
  parseBoundedEnumOf,
  parseBoundedEnumOfI,
  parseBoundedTextData,

  -- * Lenient data
  LenientData (..),

  -- * Other helpers
  showTextData,
  readTextData,
) where

import           Web.Internal.HttpApiData

-- $setup
--
-- >>> :set -XOverloadedStrings
-- >>> import Data.Text (Text)
-- >>> import Data.ByteString.Builder (toLazyByteString)
-- >>> import Control.Applicative
-- >>> import Data.Int
-- >>> import Data.Version

-- $examples
--
-- When constructing a URL, encode each component once. A slash in a
-- path segment and an ampersand in a query value are part of the data.
--
-- >>> toUrlPiece ("a/b c" :: Text)
-- "a/b c"
-- >>> toLazyByteString (toEncodedUrlPiece ("a/b c" :: Text))
-- "a%2Fb%20c"
-- >>> toQueryParam ("a+b&c" :: Text)
-- "a+b&c"
-- >>> toLazyByteString (toEncodedQueryParam ("a+b&c" :: Text))
-- "a%2Bb%26c"
--
-- Booleans:
--
-- >>> toUrlPiece True
-- "true"
-- >>> parseUrlPiece "false" :: Either Text Bool
-- Right False
-- >>> parseUrlPieces ["true", "false", "undefined"] :: Either Text [Bool]
-- Left "could not parse: `undefined'"
--
-- Use t'LenientData' to keep the result for each parameter when one fails
-- to parse.
--
-- >>> let flags = ["true", "maybe", "false"] :: [Text]
-- >>> parseQueryParams flags :: Either Text [Bool]
-- Left "could not parse: `maybe'"
-- >>> let results = parseQueryParams flags :: Either Text [LenientData Bool]
-- >>> fmap (map getLenientData) results
-- Right [Right True,Left "could not parse: `maybe'",Right False]
--
-- Numbers:
--
-- >>> toQueryParam (45.2 :: Double)
-- "45.2"
-- >>> parseQueryParam "452" :: Either Text Int
-- Right 452
-- >>> toQueryParams [1..5] :: [Text]
-- ["1","2","3","4","5"]
-- >>> parseQueryParams ["127", "255"] :: Either Text [Int8]
-- Left "out of bounds: `255' (should be between -128 and 127)"
--
-- Strings:
--
-- >>> toHeader ("hello" :: Text)
-- "hello"
-- >>> parseHeader "world" :: Either Text String
-- Right "world"
--
-- Calendar day:
--
-- >>> import Data.Time.Compat (fromGregorian, toGregorian)
-- >>> toQueryParam (fromGregorian 2015 10 03)
-- "2015-10-03"
-- >>> toGregorian <$> parseQueryParam "2016-12-01"
-- Right (2016,12,1)

