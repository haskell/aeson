{-# LANGUAGE TemplateHaskell #-}

-- | Check how much GHC allocates when compiling Generic-derived instances.
--
-- This runs GHC on each module of 'testCases' and fails if GHC allocates more
-- than a given number of bytes for any of them. It uses the GHC that compiled this test, with
-- the same packages (aeson, generically), by recording GHC's executable and
-- package flags at compile time with Template Haskell.
--
-- Usage:
--
-- > cabal test aeson-compile-time --test-options=--alloc-limit=MODULE=BYTES
--
-- where MODULE is one of the names in 'testCases' (e.g. Generic30). The
-- option may be repeated.

-- The test modules use aeson: it is a dependency of this test so that its
-- package is in 'ghcArgs'. This import keeps -Wunused-packages quiet.
import Data.Aeson ()

import Control.Monad (forM, unless)
import Data.List (isPrefixOf, stripPrefix)
import Data.Maybe (fromMaybe)
import GHC.ResponseFile (getArgsWithResponseFiles)
import Language.Haskell.TH.Syntax (lift, runIO)
import System.Directory (getTemporaryDirectory)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

-- | The modules to compile (in compile-time/), with the default limit on the
-- bytes allocated by GHC to compile each.
testCases :: [(String, Double)]
testCases =
  [ ("Generic30", 2.5e9)    -- Measured: ~1.9e9 with GHC 9.14.1
  , ("Generic1_10", 3.2e9)  -- Measured: ~2.6e9 with GHC 9.14.1
  ]

-- | The GHC that compiled this module.
ghc :: FilePath
ghc = $(runIO getExecutablePath >>= lift)

-- | The command line of the GHC that compiled this module. (cabal passes most
-- of it in a response file, which getArgsWithResponseFiles expands.)
ghcArgs :: [String]
ghcArgs = $(runIO getArgsWithResponseFiles >>= lift)

-- | The flags of 'ghcArgs' that select GHC's libdir and packages.
packageFlags :: [String]
packageFlags = select ghcArgs
  where
    select (flag : arg : rest)
      | flag `elem` ["-package-db", "-package-id", "-package-env"] = flag : arg : select rest
    select (flag : rest)
      | flag `elem` ["-hide-all-packages", "-clear-package-db", "-global-package-db", "-no-user-package-db"]
        || "-B" `isPrefixOf` flag = flag : select rest
      | otherwise = select rest
    select [] = []

main :: IO ()
main = do
  args <- getArgs
  overrides <- forM args $ \arg -> case break (== '=') <$> stripPrefix "--alloc-limit=" arg of
    Just (name, '=' : n) | Just limit <- readMaybe n, name `elem` map fst testCases -> return (name, limit)
    _ -> fail "Usage: aeson-compile-time [--alloc-limit=MODULE=BYTES]..."
  tmp <- getTemporaryDirectory
  oks <- forM testCases $ \(name, defaultLimit) -> do
    let limit = fromMaybe defaultLimit (lookup name overrides)
    allocated <- compile tmp name
    putStrLn $ name ++ ": GHC allocated " ++ show allocated ++ " bytes (limit: " ++ show limit ++ ")"
    if allocated > limit
      then putStrLn "FAIL: allocations exceed the limit" >> return False
      else putStrLn "OK" >> return True
  unless (and oks) exitFailure

-- | Compile compile-time/NAME.hs and return the bytes allocated by GHC.
compile :: FilePath -> String -> IO Double
compile tmp name = do
  (code, out, err) <- readProcessWithExitCode ghc
    (packageFlags ++
      [ "-O1", "-fforce-recomp", "-no-link", "-outputdir", tmp </> "aeson-compile-time"
      , "compile-time" </> (name ++ ".hs")
      , "+RTS", "-t", "--machine-readable", "-RTS"
      ]) ""
  case code of
    ExitSuccess -> return ()
    ExitFailure _ -> do
      putStr out
      putStr err
      putStrLn $ "FAIL: could not compile " ++ name ++ ".hs"
      exitFailure
  -- GHC prints its statistics on stderr, as a list of key-value pairs.
  let stats = unlines (dropWhile (not . (" [(" `isPrefixOf`)) (lines err))
  case readMaybe stats >>= lookup "bytes allocated" >>= readMaybe of
    Just n -> return n
    Nothing -> fail "Could not read the bytes allocated from GHC's statistics"
