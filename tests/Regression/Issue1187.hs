{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
module Regression.Issue1187 (issue1187) where

import Control.Exception (try)
import Data.Aeson
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase)
#if MIN_VERSION_exceptions(0,10,10)
import Control.Monad (ap, liftM)
import Control.Monad.Catch (MonadThrow (..))
import GHC.Stack (CallStack, HasCallStack, callStack, getCallStack)
import Test.Tasty.HUnit (assertBool)
#endif

#if MIN_VERSION_exceptions(0,10,10)
newtype CaptureStack a = CaptureStack { runCaptureStack :: Either CallStack a }

instance Functor CaptureStack where
    fmap = liftM

instance Applicative CaptureStack where
    pure = CaptureStack . Right
    (<*>) = ap

instance Monad CaptureStack where
    CaptureStack (Left cs) >>= _ = CaptureStack (Left cs)
    CaptureStack (Right x) >>= f = f x

instance MonadThrow CaptureStack where
    throwM _ = CaptureStack (Left callStack)

assertStackHas :: String -> CaptureStack Int -> IO ()
assertStackHas expectedFrame action = case runCaptureStack action of
    Right _ -> assertFailure "Expected CaptureStack to capture a thrown exception"
    Left cs -> do
        let frames = map fst (getCallStack cs)
        assertBool
            ("Expected " ++ show expectedFrame ++ " in call stack, got: " ++ show frames)
            (expectedFrame `elem` frames)

callThrowDecode :: HasCallStack => CaptureStack Int
callThrowDecode = throwDecode "nll"

callThrowDecodeTrailing :: HasCallStack => CaptureStack Int
callThrowDecodeTrailing = throwDecode "1 2"

callThrowDecodeTypeError :: HasCallStack => CaptureStack Int
callThrowDecodeTypeError = throwDecode "\"x\""

callThrowDecode' :: HasCallStack => CaptureStack Int
callThrowDecode' = throwDecode' "nll"

callThrowDecodeStrict :: HasCallStack => CaptureStack Int
callThrowDecodeStrict = throwDecodeStrict "nll"

callThrowDecodeStrict' :: HasCallStack => CaptureStack Int
callThrowDecodeStrict' = throwDecodeStrict' "nll"

callThrowDecodeStrictText :: HasCallStack => CaptureStack Int
callThrowDecodeStrictText = throwDecodeStrictText "nll"
#endif

assertThrowsAeson :: IO Int -> IO ()
assertThrowsAeson action = do
    res <- try action
    case res of
        Left (AesonException _) -> pure ()
        Right _ -> assertFailure "Expected AesonException"

issue1187 :: TestTree
issue1187 = testGroup "Issue #1187"
    [ testCase "throwDecode throws AesonException" $ do
        assertThrowsAeson (throwDecode "nll")
        assertThrowsAeson (throwDecode "1 2")
        assertThrowsAeson (throwDecode "\"x\"")
    , testCase "throwDecode' throws AesonException" $
        assertThrowsAeson (throwDecode' "nll")
    , testCase "throwDecodeStrict throws AesonException" $
        assertThrowsAeson (throwDecodeStrict "nll")
    , testCase "throwDecodeStrict' throws AesonException" $
        assertThrowsAeson (throwDecodeStrict' "nll")
    , testCase "throwDecodeStrictText throws AesonException" $
        assertThrowsAeson (throwDecodeStrictText "nll")
#if MIN_VERSION_exceptions(0,10,10)
    , testCase "throwDecode includes call site in CallStack" $ do
        assertStackHas "callThrowDecode" callThrowDecode
        assertStackHas "callThrowDecodeTrailing" callThrowDecodeTrailing
        assertStackHas "callThrowDecodeTypeError" callThrowDecodeTypeError
    , testCase "throwDecode' includes call site in CallStack" $
        assertStackHas "callThrowDecode'" callThrowDecode'
    , testCase "throwDecodeStrict includes call site in CallStack" $
        assertStackHas "callThrowDecodeStrict" callThrowDecodeStrict
    , testCase "throwDecodeStrict' includes call site in CallStack" $
        assertStackHas "callThrowDecodeStrict'" callThrowDecodeStrict'
    , testCase "throwDecodeStrictText includes call site in CallStack" $
        assertStackHas "callThrowDecodeStrictText" callThrowDecodeStrictText
#endif
    ]
