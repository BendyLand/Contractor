module Contractor.Toolchain
  ( Toolchain(..)
  , BuiltContract(..)
  , detectToolchain
  , buildContractLibrary
  , runCompilerWrapper
  , runPreload
  ) where

import Contractor.CParser (parseCDeclarations)
import Contractor.Codegen
  ( ContractMeta(..)
  , extractContractMetadata
  , generateCBridge
  , generateHaskellShim
  , generateWrapBinder
  )
import Contractor.Types (CFuncDecl(..))
import Control.Exception (IOException, catch)
import Control.Monad (filterM, unless, when)
import qualified Data.ByteString as BS
import Data.Bits (shiftL, (.|.))
import Data.Char (isAlphaNum, isSpace)
import Data.List (dropWhileEnd, intercalate, isPrefixOf, isSuffixOf, nub)
import Data.Maybe (fromMaybe)
import Data.Word (Word16, Word32, Word64)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , findExecutable
  , getHomeDirectory
  , makeAbsolute
  )
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode(..), exitWith)
import System.FilePath
  ( dropExtension
  , takeDirectory
  , takeFileName
  , (</>)
  )
import System.IO (hPutStrLn, stderr)
import System.Process
  ( CreateProcess(..)
  , proc
  , rawSystem
  , readProcess
  , waitForProcess
  , withCreateProcess
  )

data Toolchain = Toolchain
  { tcGhc        :: FilePath
  , tcGhcPkg     :: FilePath
  , tcGhcVersion :: String
  , tcCc         :: FilePath
  , tcRtsLib     :: String
  , tcDynLibDirs :: [FilePath]
  , tcElfInterp  :: Maybe FilePath
  } deriving (Eq, Show)

data BuiltContract = BuiltContract
  { bcSoPath       :: FilePath
  , bcWrapBindPath :: FilePath
  , bcActiveDecls  :: [CFuncDecl]
  , bcToolchain    :: Toolchain
  } deriving (Eq, Show)

detectToolchain :: IO Toolchain
detectToolchain = do
  ghcPath <- locateGhc
  ghcPkgPath <- locateGhcPkg ghcPath
  infoRaw <- readProcess ghcPath ["--info"] ""
  let infoPairs = read infoRaw :: [(String, String)]
      ghcVer    = fromMaybe (error "[contractor] missing Project version in ghc --info")
                            (lookup "Project version" infoPairs)
      ghcCc     = fromMaybe "cc" (lookup "C compiler command" infoPairs)
      mUnlit    = lookup "unlit command" infoPairs

  envCc <- lookupEnv "CONTRACTOR_CC"
  let ccCmd = fromMaybe ghcCc envCc

  dynDirsRaw <- readProcess ghcPkgPath
                  ["field", "rts", "dynamic-library-dirs", "--simple-output", "--expand-pkgroot"]
                  ""
  rtsLibsRaw <- readProcess ghcPkgPath
                  ["field", "rts", "hs-libraries", "--simple-output"]
                  ""
  let dynDirs = nub (words dynDirsRaw)
      rtsBase = case words rtsLibsRaw of
                  (lib0 : _) -> lib0
                  []         -> "HSrts-1.0.2"
      rtsDynLib = rtsBase ++ "-ghc" ++ ghcVer

  mInterp <- detectGhcDynamicLinker ghcCc mUnlit

  return Toolchain
    { tcGhc        = ghcPath
    , tcGhcPkg     = ghcPkgPath
    , tcGhcVersion = ghcVer
    , tcCc         = ccCmd
    , tcRtsLib     = rtsDynLib
    , tcDynLibDirs = dynDirs
    , tcElfInterp  = mInterp
    }

locateGhc :: IO FilePath
locateGhc = do
  mEnv <- lookupEnv "CONTRACTOR_GHC"
  case mEnv of
    Just p  -> return p
    Nothing -> do
      mPath <- findExecutable "ghc"
      case mPath of
        Just p  -> return p
        Nothing -> do
          home <- getHomeDirectory `catchIO` const (return "")
          let fallbacks =
                [ home </> ".nix-profile/bin/ghc"
                , home </> ".ghcup/bin/ghc"
                , "/usr/bin/ghc"
                ]
          existing <- filterM doesFileExist fallbacks
          case existing of
            (p : _) -> return p
            []      -> failWith "Could not find 'ghc' on PATH (or ~/.nix-profile/bin/ghc, ~/.ghcup/bin/ghc). Set CONTRACTOR_GHC if installed elsewhere."

locateGhcPkg :: FilePath -> IO FilePath
locateGhcPkg ghcPath = do
  let sibling = takeDirectory ghcPath </> "ghc-pkg"
  hasSibling <- doesFileExist sibling
  if hasSibling
    then return sibling
    else do
      mPath <- findExecutable "ghc-pkg"
      case mPath of
        Just p  -> return p
        Nothing -> failWith ("Could not find 'ghc-pkg' alongside " ++ ghcPath)

detectGhcDynamicLinker :: FilePath -> Maybe FilePath -> IO (Maybe FilePath)
detectGhcDynamicLinker ccPath mUnlit = do
  let nixDynFile = takeDirectory (takeDirectory ccPath) </> "nix-support/dynamic-linker"
  hasNixDyn <- doesFileExist nixDynFile
  if hasNixDyn
    then do
      txt <- readFile nixDynFile
      let p = trim txt
      return (if null p then Nothing else Just p)
    else case mUnlit of
           Just unlitPath -> readElfInterpreter unlitPath
           Nothing        -> return Nothing

-- | Read ELF64 little-endian PT_INTERP string from an executable, if present.
readElfInterpreter :: FilePath -> IO (Maybe FilePath)
readElfInterpreter path =
  (do exists <- doesFileExist path
      if not exists
        then return Nothing
        else do
          bs <- BS.readFile path
          return (parseElf64Interp bs))
    `catchIO` const (return Nothing)

parseElf64Interp :: BS.ByteString -> Maybe FilePath
parseElf64Interp bs
  | BS.length bs < 64 = Nothing
  | BS.index bs 0 /= 0x7F
    || BS.index bs 1 /= 0x45 -- 'E'
    || BS.index bs 2 /= 0x4C -- 'L'
    || BS.index bs 3 /= 0x46 -- 'F'
    || BS.index bs 4 /= 2    -- ELFCLASS64
    || BS.index bs 5 /= 1    -- ELFDATA2LSB
    = Nothing
  | otherwise =
      let phoff     = fromIntegral (rd64 32) :: Int
          phentsize = fromIntegral (rd16 54) :: Int
          phnum     = fromIntegral (rd16 56) :: Int
          findInterp i
            | i >= phnum = Nothing
            | otherwise =
                let off = phoff + i * phentsize
                in if off + 56 > BS.length bs
                     then Nothing
                     else
                       let pType = rd32 off
                       in if pType == 3 -- PT_INTERP
                            then
                              let pOffset = fromIntegral (rd64 (off + 8)) :: Int
                                  pFilesz = fromIntegral (rd64 (off + 32)) :: Int
                              in if pOffset + pFilesz <= BS.length bs && pFilesz > 0
                                   then
                                     let slice = BS.takeWhile (/= 0) (BS.take pFilesz (BS.drop pOffset bs))
                                     in Just (map (toEnum . fromIntegral) (BS.unpack slice))
                                   else Nothing
                            else findInterp (i + 1)
      in findInterp 0
  where
    rd16 :: Int -> Word16
    rd16 o = fromIntegral (BS.index bs o)
         .|. (fromIntegral (BS.index bs (o + 1)) `shiftL` 8)

    rd32 :: Int -> Word32
    rd32 o = fromIntegral (BS.index bs o)
         .|. (fromIntegral (BS.index bs (o + 1)) `shiftL` 8)
         .|. (fromIntegral (BS.index bs (o + 2)) `shiftL` 16)
         .|. (fromIntegral (BS.index bs (o + 3)) `shiftL` 24)

    rd64 :: Int -> Word64
    rd64 o = fromIntegral (rd32 o)
         .|. (fromIntegral (rd32 (o + 4)) `shiftL` 32)

-- | Compile a user's Contracts.hs + C header into a dual-mode shared library (.so).
buildContractLibrary :: FilePath -> Maybe FilePath -> Maybe FilePath -> IO BuiltContract
buildContractLibrary contractHsPath mExplicitHeader mOutSo = do
  tc <- detectToolchain
  hasContract <- doesFileExist contractHsPath
  unless hasContract $
    failWith ("Contract file does not exist: " ++ contractHsPath)

  absContractHs <- makeAbsolute contractHsPath
  contractSrc   <- readFile absContractHs
  let meta = extractContractMetadata contractSrc

  headerPath <- resolveHeaderPath absContractHs mExplicitHeader (metaHeader meta)
  headerSrc  <- readFile headerPath
  let (allDecls, _skipped) = parseCDeclarations headerSrc

  when (null (metaWrappedFns meta)) $
    failWith ("No top-level `wrap_<fn>` functions found in " ++ contractHsPath)

  activeDecls <- mapM (lookupDecl headerPath allDecls) (metaWrappedFns meta)

  let safeMod    = sanitizeFileTag (metaModuleName meta)
      workDirRel = ".contractor" </> safeMod
  createDirectoryIfMissing True workDirRel
  workDir <- makeAbsolute workDirRel

  let shimModName  = "ContractorShim_" ++ safeMod
      shimHsPath   = workDir </> (shimModName ++ ".hs")
      bridgeCPath  = workDir </> "bridge.c"
      wrapBindPath = workDir </> "wrap_bind.c"
      defaultSo    = workDir </> ("libcontractor_" ++ safeMod ++ ".so")

  outSoPath <- makeAbsolute (fromMaybe defaultSo mOutSo)
  createDirectoryIfMissing True (takeDirectory outSoPath)

  writeFile shimHsPath   (generateHaskellShim shimModName (metaModuleName meta) activeDecls (metaHasOnExit meta))
  writeFile bridgeCPath  (generateCBridge activeDecls)
  writeFile wrapBindPath (generateWrapBinder activeDecls)

  let rpathFlags = [ "-optl-Wl,-rpath," ++ d | d <- tcDynLibDirs tc ]
      ghcArgs =
        [ "-no-user-package-db"
        , "-package-env", "-"
        , "-O1"
        , "-v0"
        , "-shared"
        , "-dynamic"
        , "-fPIC"
        , "-i" ++ takeDirectory absContractHs
        , "-i" ++ workDir
        , "-odir", workDir
        , "-hidir", workDir
        , "-stubdir", workDir
        , "-l" ++ tcRtsLib tc
        ]
        ++ rpathFlags
        ++ [ absContractHs, shimHsPath, bridgeCPath, "-o", outSoPath ]

  ec <- rawSystem (tcGhc tc) ghcArgs
  case ec of
    ExitSuccess   -> return ()
    ExitFailure c -> failWith ("GHC failed while compiling contract library (exit " ++ show c ++ ")")

  return BuiltContract
    { bcSoPath       = outSoPath
    , bcWrapBindPath = wrapBindPath
    , bcActiveDecls  = activeDecls
    , bcToolchain    = tc
    }
  where
    resolveHeaderPath _ (Just explicitH) _ = do
      exists <- doesFileExist explicitH
      unless exists $ failWith ("Header file not found: " ++ explicitH)
      makeAbsolute explicitH
    resolveHeaderPath absHs Nothing (Just pragmaH) = do
      let relToHs = takeDirectory absHs </> pragmaH
      hasRel <- doesFileExist relToHs
      if hasRel
        then makeAbsolute relToHs
        else do
          hasCwd <- doesFileExist pragmaH
          if hasCwd
            then makeAbsolute pragmaH
            else failWith ("Header file '" ++ pragmaH ++ "' (from -- @header in " ++ absHs ++ ") not found.")
    resolveHeaderPath absHs Nothing Nothing =
      failWith ("No C header specified. Add `-- @header path/to/header.h` at the top of " ++ absHs ++ " or pass `--header <file.h>`.")

    lookupDecl hdrPath decls fn =
      case [ d | d <- decls, funcName d == fn ] of
        (d : _) -> return d
        [] ->
          let known = intercalate ", " (map funcName decls)
          in failWith $
               "Contract defines `wrap_" ++ fn ++ "`, but `" ++ fn ++ "` was not found in " ++ hdrPath
               ++ (if null known then " (no C declarations parsed)." else "\nAvailable C functions: " ++ known)

    sanitizeFileTag = map (\c -> if isAlphaNum c || c == '_' then c else '_')

-- | Compile/link C code via GCC with automatic `-Wl,--wrap=<fn>` interception.
-- Supports both single-step (`contractor cc Contracts.hs app.c driver.c -o app`)
-- and multi-step Makefile builds (`-c` compile-only steps pass straight through).
runCompilerWrapper :: FilePath -> Maybe FilePath -> [String] -> IO ()
runCompilerWrapper contractHsPath mHeader ccArgs = do
  let isCompileOnly = any (`elem` ["-c", "-E", "-S"]) ccArgs
  if isCompileOnly
    then do
      tc <- detectToolchain
      ec <- rawSystem (tcCc tc) ccArgs
      exitWith ec
    else do
      bc <- buildContractLibrary contractHsPath mHeader Nothing
      let soPath  = bcSoPath bc
          soDir   = takeDirectory soPath
          soFile  = takeFileName soPath
          libFlag = case stripLibSo soFile of
                      Just stem -> "-l" ++ stem
                      Nothing   -> soPath
          wrapFlags = [ "-Wl,--wrap=" ++ funcName d | d <- bcActiveDecls bc ]
          fullArgs  =
            ccArgs
            ++ [ bcWrapBindPath bc ]
            ++ wrapFlags
            ++ [ "-L" ++ soDir
               , libFlag
               , "-Wl,-rpath," ++ soDir
               ]
      ec <- rawSystem (tcCc (bcToolchain bc)) fullArgs
      exitWith ec
  where
    stripLibSo f
      | "lib" `isPrefixOf` f && ".so" `isSuffixOf` f =
          Just (drop 3 (dropExtension f))
      | otherwise = Nothing

-- | Build `libcontractor.so` and run an existing binary under `LD_PRELOAD` (zero C recompilation).
runPreload :: FilePath -> Maybe FilePath -> FilePath -> [String] -> IO ()
runPreload contractHsPath mHeader targetProg progArgs = do
  bc <- buildContractLibrary contractHsPath mHeader Nothing
  let soPath = bcSoPath bc
      tc     = bcToolchain bc

  progPath <- resolveExecutable targetProg
  mProgInterp <- readElfInterpreter progPath
  baseEnv <- getEnvironment

  let existingPreload = lookup "LD_PRELOAD" baseEnv
      combinedPreload = case existingPreload of
                          Just p | not (null p) -> soPath ++ ":" ++ p
                          _                     -> soPath
      envWithPreload  = ("LD_PRELOAD", combinedPreload) : filter ((/= "LD_PRELOAD") . fst) baseEnv

  -- If GHC uses a newer isolated glibc dynamic loader (e.g. Nix GHC on Ubuntu/Debian)
  -- and targetProg is an ELF binary linked against the host's older ld-linux, invoke
  -- GHC's backwards-compatible ld-linux directly with `--preload` so both load cleanly.
  case (tcElfInterp tc, mProgInterp) of
    (Just ghcInterp, Just progInterp)
      | ghcInterp /= progInterp -> do
          let cp = (proc ghcInterp (["--preload", soPath, progPath] ++ progArgs))
                     { env = Just baseEnv }
          ec <- runProcessInherited cp
          exitWith ec
    _ -> do
      let cp = (proc progPath progArgs) { env = Just envWithPreload }
      ec <- runProcessInherited cp
      exitWith ec
  where
    resolveExecutable p
      | '/' `elem` p = do
          exists <- doesFileExist p
          unless exists $ failWith ("Target executable not found: " ++ p)
          makeAbsolute p
      | otherwise = do
          mFound <- findExecutable p
          case mFound of
            Just found -> return found
            Nothing    -> failWith ("Executable not found on PATH: " ++ p)

    runProcessInherited cp =
      withCreateProcess cp (\_ _ _ ph -> waitForProcess ph)

catchIO :: IO a -> (IOException -> IO a) -> IO a
catchIO = catch

failWith :: String -> IO a
failWith msg = do
  hPutStrLn stderr ("[contractor] error: " ++ msg)
  exitWith (ExitFailure 1)

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
