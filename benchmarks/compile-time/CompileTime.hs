{-# LANGUAGE TemplateHaskell #-}

-- | Check how much GHC allocates when compiling Generic-derived instances.
--
-- This runs GHC on compile-time/Generic30.hs and fails if GHC allocates more
-- than a given number of bytes. It uses the GHC that compiled this test, with
-- the same packages (aeson, generically), by recording GHC's executable and
-- package flags at compile time with Template Haskell.
--
-- Usage:
--
-- > cabal test aeson-compile-time --test-options=--alloc-limit=BYTES

-- Generic30.hs uses aeson: it is a dependency of this test so that its
-- package is in 'ghcArgs'. This import keeps -Wunused-packages quiet.
import Data.Aeson ()

import Data.List (isPrefixOf, stripPrefix)
import GHC.ResponseFile (getArgsWithResponseFiles)
import Language.Haskell.TH.Syntax (lift, runIO)
import System.Directory (getTemporaryDirectory)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

-- | Default limit on the bytes allocated by GHC to compile Generic30.hs.
-- (Measured: ~2.4e9 with GHC 9.14.1.)
defaultAllocLimit :: Double
defaultAllocLimit = 3e9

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
  limit <- case args of
    [] -> return defaultAllocLimit
    [arg] | Just n <- readMaybe =<< stripPrefix "--alloc-limit=" arg -> return n
    _ -> fail "Usage: aeson-compile-time [--alloc-limit=BYTES]"
  tmp <- getTemporaryDirectory
  (code, out, err) <- readProcessWithExitCode ghc
    (packageFlags ++
      [ "-O1", "-fforce-recomp", "-no-link", "-outputdir", tmp </> "aeson-compile-time"
      , "compile-time" </> "Generic30.hs"
      , "+RTS", "-t", "--machine-readable", "-RTS"
      ]) ""
  case code of
    ExitSuccess -> return ()
    ExitFailure _ -> do
      putStr out
      putStr err
      putStrLn "FAIL: could not compile Generic30.hs"
      exitFailure
  -- GHC prints its statistics on stderr, as a list of key-value pairs.
  let stats = unlines (dropWhile (not . (" [(" `isPrefixOf`)) (lines err))
  allocated <- case readMaybe stats >>= lookup "bytes allocated" >>= readMaybe of
    Just n -> return (n :: Double)
    Nothing -> fail "Could not read the bytes allocated from GHC's statistics"
  putStrLn $ "GHC allocated " ++ show allocated ++ " bytes (limit: " ++ show limit ++ ")"
  if allocated > limit
    then putStrLn "FAIL: allocations exceed the limit" >> exitFailure
    else putStrLn "OK"
