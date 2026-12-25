# http-api-data

[![Haskell-CI](https://github.com/fizruk/http-api-data/actions/workflows/haskell-ci.yml/badge.svg?branch=master)](https://github.com/fizruk/http-api-data/actions/workflows/haskell-ci.yml)
[![Hackage package](https://img.shields.io/hackage/v/http-api-data.svg)](https://hackage.haskell.org/package/http-api-data)
[![Stackage LTS](https://stackage.org/package/http-api-data/badge/lts)](https://stackage.org/lts/package/http-api-data)
[![Stackage Nightly](https://stackage.org/package/http-api-data/badge/nightly)](https://stackage.org/nightly/package/http-api-data)

Use [Web.HttpApiData](https://hackage.haskell.org/package/http-api-data/docs/Web-HttpApiData.html) to convert a single path segment, query parameter, or HTTP header to and from a Haskell value. Use [Web.FormUrlEncoded](https://hackage.haskell.org/package/http-api-data/docs/Web-FormUrlEncoded.html) for a whole form or query string.

## Single values

To try the examples, run `cabal repl` and import `Web.HttpApiData` and `Web.FormUrlEncoded`.

```ghci
>>> :set -XOverloadedStrings
>>> import Data.Text (Text)
>>> import Data.ByteString.Builder (toLazyByteString)
```

`ToHttpApiData` renders a value. The result type of a `FromHttpApiData` parser determines how to read it.

```ghci
>>> toUrlPiece True
"true"
>>> parseUrlPiece "false" :: Either Text Bool
Right False
```

Query parameters are also represented as `Text`.

```ghci
>>> toQueryParam (45.2 :: Double)
"45.2"
>>> parseQueryParam "452" :: Either Text Int
Right 452
```

Header values are `ByteString`s.

```ghci
>>> toHeader ("hello" :: Text)
"hello"
>>> parseHeader "world" :: Either Text String
Right "world"
```

Dates use ISO 8601.

```ghci
>>> import Data.Time.Compat (fromGregorian, toGregorian)
>>> toQueryParam (fromGregorian 2015 10 03)
"2015-10-03"
>>> toGregorian <$> parseQueryParam "2016-12-01"
Right (2016,12,1)
```

## Encoding a URL

If your framework percent-encodes path segments and query parameters, pass it the text from `toUrlPiece` or `toQueryParam`. When building a URL yourself, use the encoded variants so that special characters in a value do not become separators.

```ghci
>>> toUrlPiece ("a/b c" :: Text)
"a/b c"
>>> toLazyByteString (toEncodedUrlPiece ("a/b c" :: Text))
"a%2Fb%20c"
>>> toQueryParam ("a+b&c" :: Text)
"a+b&c"
>>> toLazyByteString (toEncodedQueryParam ("a+b&c" :: Text))
"a%2Bb%26c"
```

## Parsing several values

By default, one invalid parameter causes the whole parse to fail. Use `LenientData` to keep the result for each parameter.

```ghci
>>> let flags = ["true", "maybe", "false"] :: [Text]
>>> parseQueryParams flags :: Either Text [Bool]
Left "could not parse: `maybe'"
>>> let results = parseQueryParams flags :: Either Text [LenientData Bool]
>>> fmap (map getLenientData) results
Right [Right True,Left "could not parse: `maybe'",Right False]
```

## Records as query parameters

Use `ToForm` and `FromForm` when a record spans several parameters. The generic instances use field names as keys. Here we strip the `arg` prefix and convert the rest of each name to lower case.

```ghci
>>> :set -XDeriveGeneric -XOverloadedStrings
>>> import Data.Char (toLower)
>>> import Data.Text (Text)
>>> import GHC.Generics (Generic)
>>> data Args = Args { argLimit :: Int, argOffset :: Int, argSearch :: Text } deriving (Generic, Show)
>>> let options = defaultFormOptions { fieldLabelModifier = map toLower . drop 3 }
>>> instance ToForm Args where toForm = genericToForm options
>>> instance FromForm Args where fromForm = genericFromForm options
>>> urlEncodeAsFormStable (Args 10 0 "red fox")
"limit=10&offset=0&search=red%20fox"
>>> urlDecodeAsForm "limit=10&offset=0&search=red%20fox" :: Either Text Args
Right (Args {argLimit = 10, argOffset = 0, argSearch = "red fox"})
```

These functions use `application/x-www-form-urlencoded`. For a query string, omit the leading `?`. If a framework accepts decoded pairs, use `toListStable . toForm` instead.

## Repeated keys

A `Form` groups values by key. `urlDecodeForm` preserves their order within each key. The stable encoders sort the keys and keep the values in order.

```ghci
>>> lookupAll "tag" <$> urlDecodeForm "tag=red&sort=date&tag=blue"
Right ["red","blue"]
```

Use `urlDecodeParams` when you also need to know how different keys were interleaved.

```ghci
>>> urlDecodeParams "tag=red&sort=date&tag=blue"
Right [("tag","red"),("sort","date"),("tag","blue")]
```

## Contributing

Contributions and bug reports are welcome!
