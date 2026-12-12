module Main (main) where

import Contractor.CParser (parseCDeclarations)
import Contractor.Codegen (generateContractTemplate)
import Contractor.Toolchain
  ( BuiltContract(..)
  , buildContractLibrary
  , runCompilerWrapper
  , runPreload
  )
import Contractor.Types (CFuncDecl(..))
import Control.Monad (forM_, unless, when)
import Data.Char (isAlpha, isAlphaNum, toUpper)
import Data.List (intercalate)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitFailure, exitSuccess, exitWith)
import System.FilePath (takeBaseName, takeDirectory, takeFileName)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    []                       -> printUsage >> exitWith (ExitFailure 1)
    ["-h"]                   -> printUsage >> exitSuccess
    ["--help"]               -> printUsage >> exitSuccess
    ["help"]                 -> printUsage >> exitSuccess
    ("init"  : rest)         -> cmdInit rest
    ("build" : rest)         -> cmdBuild rest
    ("cc"    : rest)         -> cmdCc rest
    ("gcc"   : rest)         -> cmdCc rest
    ("run"   : rest)         -> cmdRun rest
    (unknown : _)            -> do
      hPutStrLn stderr ("[contractor] unknown command: " ++ unknown ++ "\n")
      printUsage
      exitFailure

cmdInit :: [String] -> IO ()
cmdInit args = do
  let (mHeader, outPath, force) = parseInitArgs Nothing "Contracts.hs" False args
  case mHeader of
    Nothing -> dieUsage "contractor init <header.h> [-o Contracts.hs] [--force]"
    Just hdrPath -> do
      existsHdr <- doesFileExist hdrPath
      unless existsHdr $
        dieErr ("C header/source file not found: " ++ hdrPath)

      existsOut <- doesFileExist outPath
      when (existsOut && not force) $
        dieErr (outPath ++ " already exists (pass --force to overwrite).")

      src <- readFile hdrPath
      let (decls, skipped) = parseCDeclarations src
      when (null decls) $
        dieErr ("No interceptable C function declarations found in " ++ hdrPath)

      forM_ skipped $ \msg ->
        hPutStrLn stderr ("[contractor] note: skipped " ++ msg)

      let modName = deriveModuleName outPath
          pragmaHeader
            | takeDirectory outPath == takeDirectory hdrPath = takeFileName hdrPath
            | otherwise                                      = hdrPath
          outDir = takeDirectory outPath
      when (not (null outDir) && outDir /= ".") $
        createDirectoryIfMissing True outDir

      writeFile outPath (generateContractTemplate modName pragmaHeader decls)
      putStrLn $ "[contractor] scaffolded " ++ outPath
              ++ " (" ++ show (length decls) ++ " C functions: "
              ++ intercalate ", " (map funcName decls) ++ ")"
  where
    parseInitArgs hdr out frc [] = (hdr, out, frc)
    parseInitArgs hdr _   frc ("-o" : p : rest)      = parseInitArgs hdr p frc rest
    parseInitArgs hdr _   frc ("--output" : p : rest) = parseInitArgs hdr p frc rest
    parseInitArgs hdr out _   ("-f" : rest)          = parseInitArgs hdr out True rest
    parseInitArgs hdr out _   ("--force" : rest)     = parseInitArgs hdr out True rest
    parseInitArgs Nothing out frc (p : rest)         = parseInitArgs (Just p) out frc rest
    parseInitArgs hdr out frc (_ : rest)             = parseInitArgs hdr out frc rest

cmdBuild :: [String] -> IO ()
cmdBuild args = do
  let (mContract, mHeader, mOut) = parseBuildArgs Nothing Nothing Nothing args
  case mContract of
    Nothing -> dieUsage "contractor build <Contracts.hs> [--header <header.h>] [-o libcontractor.so]"
    Just contractHs -> do
      bc <- buildContractLibrary contractHs mHeader mOut
      putStrLn $ "[contractor] built " ++ bcSoPath bc
              ++ " (guarding: " ++ intercalate ", " (map funcName (bcActiveDecls bc)) ++ ")"
  where
    parseBuildArgs c h o [] = (c, h, o)
    parseBuildArgs c _ o ("--header" : p : rest) = parseBuildArgs c (Just p) o rest
    parseBuildArgs c _ o ("-H" : p : rest)       = parseBuildArgs c (Just p) o rest
    parseBuildArgs c h _ ("-o" : p : rest)       = parseBuildArgs c h (Just p) rest
    parseBuildArgs Nothing h o (p : rest)        = parseBuildArgs (Just p) h o rest
    parseBuildArgs c h o (_ : rest)              = parseBuildArgs c h o rest

cmdCc :: [String] -> IO ()
cmdCc args =
  case parseContractPrefix args of
    Nothing ->
      dieUsage "contractor cc <Contracts.hs> [--header <header.h>] [--] <gcc-args...>"
    Just (_, _, []) ->
      dieUsage "contractor cc <Contracts.hs> [--header <header.h>] [--] <gcc-args...>"
    Just (contractHs, mHeader, ccArgs) ->
      runCompilerWrapper contractHs mHeader ccArgs

cmdRun :: [String] -> IO ()
cmdRun args =
  case parseContractPrefix args of
    Nothing ->
      dieUsage "contractor run <Contracts.hs> [--header <header.h>] [--] <program> [args...]"
    Just (_, _, []) ->
      dieUsage "contractor run <Contracts.hs> [--header <header.h>] [--] <program> [args...]"
    Just (contractHs, mHeader, prog : progArgs) ->
      runPreload contractHs mHeader prog progArgs

-- | Parse `<Contracts.hs> [--header <h>] [--] <remaining...>`
parseContractPrefix :: [String] -> Maybe (FilePath, Maybe FilePath, [String])
parseContractPrefix [] = Nothing
parseContractPrefix (contractHs : rest0) =
  let (mHdr, rest1) = consumeOpts Nothing rest0
  in Just (contractHs, mHdr, rest1)
  where
    consumeOpts _ ("--header" : p : rs) = consumeOpts (Just p) rs
    consumeOpts _ ("-H" : p : rs)       = consumeOpts (Just p) rs
    consumeOpts h ("--" : rs)           = (h, rs)
    consumeOpts h rs                    = (h, rs)

deriveModuleName :: FilePath -> String
deriveModuleName path =
  let base    = takeBaseName path
      cleaned = filter (\c -> isAlphaNum c || c == '_') base
  in case cleaned of
       [] -> "Contracts"
       (c : cs)
         | isAlpha c -> toUpper c : cs
         | otherwise -> "Contracts_" ++ cleaned

dieErr :: String -> IO a
dieErr msg = do
  hPutStrLn stderr ("[contractor] error: " ++ msg)
  exitFailure

dieUsage :: String -> IO a
dieUsage u = do
  hPutStrLn stderr ("[contractor] usage: " ++ u)
  exitFailure

printUsage :: IO ()
printUsage = putStr $ unlines
  [ "contractor — Stateful Haskell runtime contracts for unmodified C code"
  , ""
  , "Usage:"
  , "  contractor init  <header.h> [-o Contracts.hs] [--force]"
  , "      Scaffold a typed Haskell contract module from a C header or source file."
  , ""
  , "  contractor cc    <Contracts.hs> [--header <header.h>] [--] <gcc-args...>"
  , "      Compile & link C code with linker-level symbol wrapping (-Wl,--wrap)."
  , "      (Alias: `contractor gcc ...`)"
  , ""
  , "  contractor run   <Contracts.hs> [--header <header.h>] [--] <program> [args...]"
  , "      Build the contract library and run an existing dynamically-linked C binary"
  , "      under LD_PRELOAD without recompiling the C code."
  , ""
  , "  contractor build <Contracts.hs> [--header <header.h>] [-o libcontractor.so]"
  , "      Compile a standalone dual-mode contract shared library (.so)."
  ]
