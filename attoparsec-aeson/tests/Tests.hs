{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Data.Aeson.Parser (eitherDecodeWith, json, json')
import Data.Aeson.Types (Value (..))
import Data.Scientific (scientific)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import qualified Data.Attoparsec.ByteString as A
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL

main :: IO ()
main = defaultMain $ testGroup "attoparsec-aeson" [controlCharacters, exponents]

parse :: A.Parser Value -> BC.ByteString -> Either String Value
parse p = A.parseOnly (p <* A.endOfInput)

parse' :: A.Parser Value -> BC.ByteString -> Either String Value
parse' p s = case eitherDecodeWith p pure (BL.fromStrict s) of
  Left (_, e) -> Left e
  Right v -> Right v

-- | Strings with an escape or a non-ASCII character take a different path
-- from plain ASCII strings, which must reject control characters too.
controlCharacters :: TestTree
controlCharacters = testGroup "Unescaped control characters"
  [ testGroup "rejected"
    [ testCase (show s) $ do
        let msg = "Failed reading: unescaped control character " ++ suffix
        parse' json s @?= Left msg
        parse' json' s @?= Left msg
    | (s, suffix) <-
        [ ("\"\t\"", "at `\\9\"`")
        , ("\"\\\"\t\"", "at `\\9\"`")
        , ("\"\\n\NUL\"", "at `\\0\"`")
        , ("\"\195\169\t\"", "at `\\9\"`")
        , ("[\"\\u0041\n\"]", "in json list value at `\\n\"]`")
        , ("{\"\195\169\t\":1}", "in object key at `\\9\":1}`")
        ]
    ]
  , testCase "escapes and non-ASCII characters are accepted" $
      parse json "\"\\t\195\169\"" @?= Right (String "\t\233")
  ]

-- | Exponents are bounded as in Data.Aeson.Decoding.
exponents :: TestTree
exponents = testGroup "Exponents"
  [ testCase "largest" $
      parse json (BC.pack ("1e" ++ show (maxBound :: Int)))
        @?= Right (Number (scientific 1 maxBound))
  , testCase "smallest" $
      parse json (BC.pack ("1e" ++ show (minBound :: Int)))
        @?= Right (Number (scientific 1 minBound))
  , testCase "too large" $
      parse json (BC.pack ("1e" ++ show (toInteger (maxBound :: Int) + 1)))
        @?= Left "Failed reading: Scientific notation with exponent too large"
  , testCase "too small" $
      parse json (BC.pack ("1.1e" ++ show (minBound :: Int)))
        @?= Left "Failed reading: Scientific notation with exponent too small"
  , testCase "too large for json'" $
      parse json' (BC.pack ("1e" ++ show (toInteger (maxBound :: Int) + 1)))
        @?= Left "Failed reading: Scientific notation with exponent too large"
  ]
