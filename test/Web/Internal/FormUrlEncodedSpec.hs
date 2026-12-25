{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Web.Internal.FormUrlEncodedSpec (spec) where

import Control.Monad ((<=<))
import qualified Data.ByteString.Lazy.Char8 as BSL
import qualified Data.Map.Strict            as Map
import Data.Text (Text, unpack)
import Test.Hspec
import Test.QuickCheck

import GHC.Exts (fromList)

import Web.Internal.FormUrlEncoded
import Web.Internal.HttpApiData
import Web.Internal.TestInstances

spec :: Spec
spec = do
  genericSpec
  urlEncoding

genericSpec :: Spec
genericSpec = describe "Default (generic) instances" $ do

  context "ToForm" $ do

    it "contains the record names" $ property $ \(x :: SimpleRec) -> do
      let f = unForm $ toForm x
      Map.member "rec1" f `shouldBe` True
      Map.member "rec2" f `shouldBe` True

    it "contains the correct record values" $ property $ \(x :: SimpleRec) -> do
      let f = unForm $ toForm x
      Map.lookup "rec1" f `shouldBe` Just [rec1 x]
      (parseQueryParams <$> Map.lookup "rec2" f) `shouldBe` Just (Right [rec2 x])

  context "FromForm" $ do

    it "is the right inverse of ToForm" $ property $ \x (y :: Int) -> do
      let f1 = fromList [("rec1", x), ("rec2", toQueryParam y)]
          r1 = fromForm f1 :: Either Text SimpleRec
      fmap toForm r1 `shouldBe` Right f1

    it "returns the underlying error" $ do
      let f = fromList [("rec1", "anything"), ("rec2", "bad")]
          e = either id (const "no error") (fromForm f :: Either Text SimpleRec)
      unpack e `shouldContain` "input does not start with a digit"

urlEncoding :: Spec
urlEncoding = describe "urlEncoding" $ do

  -- Interleaved form fields from https://github.com/fizruk/http-api-data/issues/144
  let body = "id=2&caption=red&id=1&caption=blue"

  it "urlDecodeForm preserves the order of values for each key" $ do
    let form = urlDecodeForm body
    fmap (lookupAll "id") form `shouldBe` Right ["2", "1"]
    fmap (lookupAll "caption") form `shouldBe` Right ["red", "blue"]

  it "urlDecodeParams preserves the order of all pairs" $ do
    urlDecodeParams body `shouldBe`
      Right [("id", "2"), ("caption", "red"), ("id", "1"), ("caption", "blue")]

  it "urlEncodeFormStable sorts keys and preserves the order of their values" $ do
    fmap urlEncodeFormStable (urlDecodeForm body) `shouldBe`
      Right "caption=red&caption=blue&id=2&id=1"

  it "urlDecodeForm (urlEncodeForm x) == Right x" $ property $ \(NoEmptyKeyForm x) -> do
    urlDecodeForm (urlEncodeForm x) `shouldBe` Right x

  it "urlDecodeAsForm == (fromForm <=< urlDecodeForm)" $ property $ \(x :: BSL.ByteString) -> do
    (urlDecodeAsForm x :: Either Text Form) `shouldBe` (fromForm <=< urlDecodeForm) x

  it "urlEncodeAsForm == urlEncodeForm . toForm" $ property $ \(x :: Form) -> do
    urlEncodeAsForm x `shouldBe` (urlEncodeForm . toForm) x

  it "urlDecodeForm \"\" == Right mempty" $ do
    urlDecodeForm "" `shouldBe` Right mempty
