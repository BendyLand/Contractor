module Contractor.Codegen
  ( ContractMeta(..)
  , extractContractMetadata
  , generateContractTemplate
  , generateHaskellShim
  , generateCBridge
  , generateWrapBinder
  ) where

import Contractor.Types
import Data.Char (isAlpha, isAlphaNum, isSpace)
import Data.List (dropWhileEnd, intercalate, isPrefixOf, nub)

data ContractMeta = ContractMeta
  { metaModuleName :: String
  , metaHeader     :: Maybe FilePath
  , metaWrappedFns :: [String]
  , metaHasOnExit  :: Bool
  } deriving (Eq, Show)

-- | Inspect a user's Contracts.hs file to find its module name, @header pragma,
-- defined `wrap_<fn>` hooks, and optional `onExit` hook.
extractContractMetadata :: String -> ContractMeta
extractContractMetadata src =
  let ls        = lines src
      hdr       = parseHeaderPragma ls
      modName   = parseModuleName ls
      topIdents = nub (concatMap parseTopLevelIdent ls)
      wrapped   = nub [ drop 5 ident | ident <- topIdents, "wrap_" `isPrefixOf` ident, length ident > 5 ]
      hasExit   = "onExit" `elem` topIdents
  in ContractMeta
       { metaModuleName = modName
       , metaHeader     = hdr
       , metaWrappedFns = wrapped
       , metaHasOnExit  = hasExit
       }
  where
    parseHeaderPragma [] = Nothing
    parseHeaderPragma (l : rest) =
      let t = trim l
      in if "--" `isPrefixOf` t
           then case words (drop 2 t) of
                  ("@header" : path : _)     -> Just (trim path)
                  ("@header:" : path : _)    -> Just (trim path)
                  _                          -> parseHeaderPragma rest
           else parseHeaderPragma rest

    parseModuleName [] = "Contracts"
    parseModuleName (l : rest) =
      case words (trim l) of
        ("module" : name : _) | isValidModName name -> name
        _ -> parseModuleName rest

    isValidModName [] = False
    isValidModName s  = all (\c -> isAlphaNum c || c == '_' || c == '.') s

    -- Only top-level bindings (no leading indentation)
    parseTopLevelIdent [] = []
    parseTopLevelIdent l@(c : _)
      | isSpace c = []
      | "--" `isPrefixOf` l = []
      | "{-" `isPrefixOf` l = []
      | isAlpha c || c == '_' =
          let ident = takeWhile (\x -> isAlphaNum x || x == '_' || x == '\'') l
          in if ident `elem` ["module", "import", "data", "type", "newtype", "class", "instance", "foreign", "infix", "infixl", "infixr", "default"]
               then []
               else [ident]
      | otherwise = []

-- | Generate an initial editable Haskell contract file for `contractor init`.
generateContractTemplate :: String -> FilePath -> [CFuncDecl] -> String
generateContractTemplate modName headerPath decls =
  unlines $
    [ "-- @header " ++ headerPath
    , "module " ++ modName ++ " where"
    , ""
    , "import Control.Concurrent.STM"
    , "import Control.Monad (when)"
    , "import Data.Int"
    , "import Data.Word"
    , "import qualified Data.Map.Strict as M"
    , "import Foreign.C.String (CString, peekCString)"
    , "import Foreign.C.Types"
    , "import Foreign.Ptr (Ptr, nullPtr)"
    , "import System.IO (hPutStrLn, stderr)"
    , "import System.IO.Unsafe (unsafePerformIO)"
    , "import System.Posix.Types (CSsize(..))"
    , ""
    , "-- Persistent contract state shared across all intercepted C calls."
    , "data ContractState = ContractState"
    , "  { totalCalls :: !Int"
    , "  } deriving (Eq, Show)"
    , ""
    , "initialState :: ContractState"
    , "initialState = ContractState"
    , "  { totalCalls = 0"
    , "  }"
    , ""
    , "stateVar :: TVar ContractState"
    , "stateVar = unsafePerformIO (newTVarIO initialState)"
    , "{-# NOINLINE stateVar #-}"
    , ""
    , "violation :: String -> IO ()"
    , "violation msg = hPutStrLn stderr (\"[CONTRACT VIOLATION] \" ++ msg)"
    , ""
    , "-- Runs automatically when the C process exits (check for leaked handles, unclosed sessions, etc.)."
    , "onExit :: IO ()"
    , "onExit = return ()"
    , ""
    ] ++ concatMap renderHookTemplate decls
  where
    renderHookTemplate decl =
      let fn      = funcName decl
          fnTy    = hsFunctionType decl
          pNames  = deduplicateNames (map paramName (funcParams decl))
          patArgs = if null pNames then "" else " " ++ unwords pNames
          callReal = if null pNames then "real" else "real " ++ unwords pNames
      in [ "-- Contract for: " ++ renderCSignature decl
         , "wrap_" ++ fn ++ " :: (" ++ fnTy ++ ") -> " ++ fnTy
         , "wrap_" ++ fn ++ " real" ++ patArgs ++ " = do"
         , "  atomically $ modifyTVar' stateVar (\\s -> s { totalCalls = totalCalls s + 1 })"
         , "  " ++ callReal
         , ""
         ]

    deduplicateNames = go []
      where
        go _ [] = []
        go seen (n : ns)
          | n `elem` seen =
              let n' = pickFresh 1
              in n' : go (n' : seen) ns
          | otherwise = n : go (n : seen) ns
          where
            pickFresh :: Int -> String
            pickFresh i =
              let candidate = n ++ "_" ++ show i
              in if candidate `elem` seen then pickFresh (i + 1) else candidate

-- | Generate the hidden FFI shim module that bridges C exports/imports to the user's module.
generateHaskellShim :: String -> String -> [CFuncDecl] -> Bool -> String
generateHaskellShim shimModName userModName decls hasOnExit =
  unlines $
    [ "module " ++ shimModName ++ " where"
    , ""
    , "import qualified " ++ userModName ++ " as U"
    , "import Data.Int"
    , "import Data.Word"
    , "import Foreign.C.String (CString)"
    , "import Foreign.C.Types"
    , "import Foreign.Ptr (Ptr)"
    , "import System.IO (hFlush, stdout, stderr)"
    , "import System.Posix.Types (CSsize(..))"
    , ""
    , "foreign export ccall \"contractor_hs_on_exit\" contractor_hs_on_exit :: IO ()"
    , ""
    , "contractor_hs_on_exit :: IO ()"
    , "contractor_hs_on_exit = do"
    , if hasOnExit then "  U.onExit" else "  return ()"
    , "  hFlush stdout"
    , "  hFlush stderr"
    , ""
    ] ++ concatMap renderShimDecl decls
  where
    renderShimDecl decl =
      let fn     = funcName decl
          fnTy   = hsFunctionType decl
          arity  = length (funcParams decl)
          vars   = [ "x" ++ show i | i <- [0 .. arity - 1] ]
          patStr = if null vars then "" else " " ++ unwords vars
          argStr = if null vars then "" else " " ++ unwords vars
      in [ "foreign import ccall \"contractor_c_real_" ++ fn ++ "\" c_real_" ++ fn ++ " :: " ++ fnTy
         , "foreign export ccall \"contractor_hs_wrap_" ++ fn ++ "\" hs_wrap_" ++ fn ++ " :: " ++ fnTy
         , ""
         , "hs_wrap_" ++ fn ++ " :: " ++ fnTy
         , "hs_wrap_" ++ fn ++ patStr ++ " = do"
         , "  res <- U.wrap_" ++ fn ++ " c_real_" ++ fn ++ argStr
         , "  hFlush stdout"
         , "  hFlush stderr"
         , "  return res"
         , ""
         ]

-- | Generate the C runtime bridge compiled into libcontractor.so.
-- Supports BOTH `-Wl,--wrap=<fn>` linker interception AND `LD_PRELOAD` interception!
generateCBridge :: [CFuncDecl] -> String
generateCBridge decls =
  unlines $
    [ "#define _GNU_SOURCE"
    , "#include <HsFFI.h>"
    , "#include <dlfcn.h>"
    , "#include <stdbool.h>"
    , "#include <stddef.h>"
    , "#include <stdint.h>"
    , "#include <stdio.h>"
    , "#include <stdlib.h>"
    , "#include <sys/types.h>"
    , ""
    , "extern void contractor_hs_on_exit(void);"
    ]
    ++ map renderExternHsWrap decls
    ++
    [ ""
    , "static int contractor_rts_ready = 0;"
    , "static __thread int contractor_in_lifecycle = 0;"
    , ""
    , "static void contractor_ensure_init(void) {"
    , "    if (!contractor_rts_ready && !contractor_in_lifecycle) {"
    , "        contractor_in_lifecycle = 1;"
    , "        int argc = 1;"
    , "        char *arg0 = \"contractor\";"
    , "        char *argv[] = { arg0, NULL };"
    , "        char **pargv = argv;"
    , "        hs_init(&argc, &pargv);"
    , "        contractor_rts_ready = 1;"
    , "        contractor_in_lifecycle = 0;"
    , "    }"
    , "}"
    , ""
    , "__attribute__((constructor))"
    , "static void contractor_boot(void) {"
    , "    contractor_ensure_init();"
    , "}"
    , ""
    , "__attribute__((destructor))"
    , "static void contractor_halt(void) {"
    , "    if (contractor_rts_ready && !contractor_in_lifecycle) {"
    , "        contractor_in_lifecycle = 1;"
    , "        contractor_hs_on_exit();"
    , "        hs_exit();"
    , "        contractor_rts_ready = 0;"
    , "        contractor_in_lifecycle = 0;"
    , "    }"
    , "}"
    , ""
    ] ++ concatMap renderCBridgeFn decls
  where
    renderExternHsWrap decl =
      "extern " ++ cTypeToC (funcRet decl) ++ " contractor_hs_wrap_" ++ funcName decl
        ++ "(" ++ cParamTypesList (funcParams decl) ++ ");"

    renderCBridgeFn decl =
      let fn      = funcName decl
          retC    = cTypeToC (funcRet decl)
          voidRet = isVoid (funcRet decl)
          retKw   = if voidRet then "" else "return "
          pTypes  = cParamTypesList (funcParams decl)
          pDecls  = cParamDeclsList (funcParams decl)
          pArgs   = cParamArgsList (funcParams decl)
      in [ "typedef " ++ retC ++ " (*contractor_fn_" ++ fn ++ "_t)(" ++ pTypes ++ ");"
         , "static contractor_fn_" ++ fn ++ "_t contractor_ptr_real_" ++ fn ++ " = NULL;"
         , ""
         , "void contractor_set_real_" ++ fn ++ "(contractor_fn_" ++ fn ++ "_t fn) {"
         , "    contractor_ptr_real_" ++ fn ++ " = fn;"
         , "}"
         , ""
         , retC ++ " contractor_c_real_" ++ fn ++ "(" ++ pDecls ++ ") {"
         , "    if (!contractor_ptr_real_" ++ fn ++ ") {"
         , "        contractor_ptr_real_" ++ fn ++ " = (contractor_fn_" ++ fn ++ "_t)dlsym(RTLD_NEXT, \"" ++ fn ++ "\");"
         , "        if (!contractor_ptr_real_" ++ fn ++ ") {"
         , "            fprintf(stderr, \"[contractor] fatal: could not resolve real symbol '" ++ fn ++ "'\\n\");"
         , "            abort();"
         , "        }"
         , "    }"
         , "    " ++ retKw ++ "contractor_ptr_real_" ++ fn ++ "(" ++ pArgs ++ ");"
         , "}"
         , ""
         , "/* Linker --wrap entrypoint */"
         , retC ++ " __wrap_" ++ fn ++ "(" ++ pDecls ++ ") {"
         , "    if (contractor_in_lifecycle) {"
         , "        " ++ retKw ++ "contractor_c_real_" ++ fn ++ "(" ++ pArgs ++ ");"
         ] ++ (if voidRet then ["        return;"] else []) ++
         [ "    }"
         , "    contractor_ensure_init();"
         , "    " ++ retKw ++ "contractor_hs_wrap_" ++ fn ++ "(" ++ pArgs ++ ");"
         , "}"
         , ""
         , "/* LD_PRELOAD entrypoint (weak so static object defs win in --wrap mode) */"
         , "__attribute__((weak))"
         , retC ++ " " ++ fn ++ "(" ++ pDecls ++ ") {"
         , "    if (contractor_in_lifecycle) {"
         , "        " ++ retKw ++ "contractor_c_real_" ++ fn ++ "(" ++ pArgs ++ ");"
         ] ++ (if voidRet then ["        return;"] else []) ++
         [ "    }"
         , "    contractor_ensure_init();"
         , "    " ++ retKw ++ "contractor_hs_wrap_" ++ fn ++ "(" ++ pArgs ++ ");"
         , "}"
         , ""
         ]

-- | Generate the tiny C binder compiled into the target executable during `contractor cc`.
-- Binds GNU ld's `__real_<fn>` directly into `libcontractor.so` at startup.
generateWrapBinder :: [CFuncDecl] -> String
generateWrapBinder decls =
  unlines $
    [ "#include <stdbool.h>"
    , "#include <stddef.h>"
    , "#include <stdint.h>"
    , "#include <sys/types.h>"
    , ""
    ]
    ++ concatMap renderExterns decls
    ++
    [ ""
    , "__attribute__((constructor))"
    , "static void contractor_bind_wrapped_symbols(void) {"
    ]
    ++ [ "    contractor_set_real_" ++ funcName d ++ "(__real_" ++ funcName d ++ ");" | d <- decls ]
    ++
    [ "}"
    ]
  where
    renderExterns decl =
      let fn     = funcName decl
          retC   = cTypeToC (funcRet decl)
          pTypes = cParamTypesList (funcParams decl)
      in [ "extern " ++ retC ++ " __real_" ++ fn ++ "(" ++ pTypes ++ ");"
         , "extern void contractor_set_real_" ++ fn ++ "(" ++ retC ++ " (*)(" ++ pTypes ++ "));"
         ]

hsFunctionType :: CFuncDecl -> String
hsFunctionType decl =
  let argTys = map (cTypeToHs . paramType) (funcParams decl)
      retTy  = "IO " ++ cTypeToHs (funcRet decl)
  in intercalate " -> " (argTys ++ [retTy])

renderCSignature :: CFuncDecl -> String
renderCSignature decl =
  let ret = cTypeToC (funcRet decl)
      ps  = if null (funcParams decl)
              then "void"
              else intercalate ", " [ cTypeToC (paramType p) ++ " " ++ paramName p | p <- funcParams decl ]
  in ret ++ " " ++ funcName decl ++ "(" ++ ps ++ ")"

cParamTypesList :: [CParam] -> String
cParamTypesList [] = "void"
cParamTypesList ps = intercalate ", " (map (cTypeToC . paramType) ps)

cParamDeclsList :: [CParam] -> String
cParamDeclsList [] = "void"
cParamDeclsList ps =
  intercalate ", " [ cTypeToC (paramType p) ++ " a" ++ show i | (i, p) <- zip [0 :: Int ..] ps ]

cParamArgsList :: [CParam] -> String
cParamArgsList ps =
  intercalate ", " [ "a" ++ show i | (i, _) <- zip [0 :: Int ..] ps ]

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
