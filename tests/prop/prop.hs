module Main (main) where

import Test.Tasty (defaultMain, testGroup)
import qualified DataFamilies.Properties as DF
import qualified ErrorMessages
import qualified Properties
import NullaryConstructors

main :: IO ()
main =defaultMain $ testGroup "tests"
  $ DF.tests
  : ErrorMessages.tests
  : Properties.tests
  : NullaryConstructors.tests
  : []
