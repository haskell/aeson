{-# LANGUAGE NoImplicitPrelude #-}

module Main (main) where

import Prelude.Compat

import Test.Tasty (defaultMain, testGroup)
import qualified UnitTests
import RFC8785

main :: IO ()
main = do
    ioTests <- UnitTests.ioTests
    let allTests = rfc8785Tests : UnitTests.tests : ioTests
    defaultMain (testGroup "tests" allTests)
