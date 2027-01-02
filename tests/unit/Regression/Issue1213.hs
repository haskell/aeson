{-# LANGUAGE OverloadedStrings #-}
module Regression.Issue1213 (issue1213) where

import Data.Aeson (DotNetTime (..), decode, eitherDecode, encode, toJSON)
import Data.Time (UTCTime (..), fromGregorian)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

issue1213 :: TestTree
issue1213 = testGroup "Issue #1213"
  [ testCase "encode and decode epoch and sub-second timestamps" $ do
      let epoch = DotNetTime (UTCTime (fromGregorian 1970 1 1) 0)
          posSub = DotNetTime (UTCTime (fromGregorian 1970 1 1) 0.5)
          negSub = DotNetTime (UTCTime (fromGregorian 1969 12 31) 86399.5)
          negOneMs = DotNetTime (UTCTime (fromGregorian 1969 12 31) 86399.999)
          negSubMs = DotNetTime (UTCTime (fromGregorian 1969 12 31) 86399.9999)
          negOneSec = DotNetTime (UTCTime (fromGregorian 1969 12 31) 86399)
          negMulti = DotNetTime (UTCTime (fromGregorian 1969 12 31) 86398.766)
          sample = DotNetTime (UTCTime (fromGregorian 2011 4 11) 67608.878)

      assertEqual "encode epoch" "\"/Date(0)/\"" (encode epoch)
      assertEqual "toJSON epoch" "\"/Date(0)/\"" (encode (toJSON epoch))
      assertEqual "decode epoch" (Right epoch) (eitherDecode "\"/Date(0)/\"")

      assertEqual "encode +500ms" "\"/Date(500)/\"" (encode posSub)
      assertEqual "decode +500ms" (Right posSub) (eitherDecode "\"/Date(500)/\"")

      assertEqual "encode -500ms" "\"/Date(-500)/\"" (encode negSub)
      assertEqual "toJSON -500ms" "\"/Date(-500)/\"" (encode (toJSON negSub))
      assertEqual "decode -500ms" (Right negSub) (eitherDecode "\"/Date(-500)/\"")

      assertEqual "encode -1ms" "\"/Date(-1)/\"" (encode negOneMs)
      assertEqual "decode -1ms" (Right negOneMs) (eitherDecode "\"/Date(-1)/\"")

      assertEqual "encode -0.1ms floors to -1ms" "\"/Date(-1)/\"" (encode negSubMs)

      assertEqual "encode -1000ms" "\"/Date(-1000)/\"" (encode negOneSec)
      assertEqual "decode -1000ms" (Right negOneSec) (eitherDecode "\"/Date(-1000)/\"")

      assertEqual "encode -1234ms" "\"/Date(-1234)/\"" (encode negMulti)
      assertEqual "decode -1234ms" (Right negMulti) (eitherDecode "\"/Date(-1234)/\"")

      assertEqual "encode sample" "\"/Date(1302547608878)/\"" (encode sample)
      assertEqual "decode sample" (Right sample) (eitherDecode "\"/Date(1302547608878)/\"")

  , testCase "reject malformed DotNetTime strings" $ do
      assertEqual "empty body" (Nothing :: Maybe DotNetTime) (decode "\"/Date()/\"")
      assertEqual "bare minus" (Nothing :: Maybe DotNetTime) (decode "\"/Date(-)/\"")
      assertEqual "decimal point" (Nothing :: Maybe DotNetTime) (decode "\"/Date(12.34)/\"")
      assertEqual "trailing garbage" (Nothing :: Maybe DotNetTime) (decode "\"/Date(123abc)/\"")
      assertEqual "missing suffix" (Nothing :: Maybe DotNetTime) (decode "\"/Date(123)\"")
      assertEqual "missing prefix" (Nothing :: Maybe DotNetTime) (decode "\"Date(123)/\"")
  ]
