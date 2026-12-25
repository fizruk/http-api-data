{-# LANGUAGE OverloadedStrings #-}
module ReadmeSpec (spec) where

import Control.Monad (forM_, unless)
import qualified Data.ByteString.Char8 as BS
import Test.Hspec (Spec, describe, expectationFailure, it, shouldSatisfy)

-- CI runs the Haddock examples with cabal-docspec.
spec :: Spec
spec = describe "README" $
  it "uses GHCi transcripts from the Haddock examples" $ do
    readme <- BS.readFile "README.md"
    sources <- mapM BS.readFile
      [ "src/Web/HttpApiData.hs"
      , "src/Web/FormUrlEncoded.hs"
      , "src/Web/Internal/FormUrlEncoded.hs"
      ]
    let examples = transcripts (BS.lines readme)
    examples `shouldSatisfy` (not . null)
    forM_ examples $ \example -> do
      let haddock = BS.unlines (map ("-- " <>) example)
      unless (any (haddock `BS.isInfixOf`) sources) $
        expectationFailure ("No matching Haddock example for:\n" ++ BS.unpack (BS.unlines example))

transcripts :: [BS.ByteString] -> [[BS.ByteString]]
transcripts [] = []
transcripts ("```ghci" : rest) =
  let (example, after) = break (== "```") rest
  in example : transcripts (drop 1 after)
transcripts (_ : rest) = transcripts rest
