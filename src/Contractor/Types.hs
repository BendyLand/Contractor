module Contractor.Types
  ( CType(..)
  , CParam(..)
  , CFuncDecl(..)
  , cTypeToC
  , cTypeToHs
  , isVoid
  ) where

data CType
  = CVoid
  | CPrim String String   -- ^ (C type spelling, Haskell FFI type spelling)
  | CCString Bool         -- ^ True = const char*, False = char*
  | CPtr String           -- ^ Original C pointer type (marshaled as Ptr () / void*)
  deriving (Eq, Show)

data CParam = CParam
  { paramType :: CType
  , paramName :: String
  } deriving (Eq, Show)

data CFuncDecl = CFuncDecl
  { funcName   :: String
  , funcRet    :: CType
  , funcParams :: [CParam]
  } deriving (Eq, Show)

isVoid :: CType -> Bool
isVoid CVoid = True
isVoid _     = False

cTypeToC :: CType -> String
cTypeToC CVoid             = "void"
cTypeToC (CPrim cTy _)     = cTy
cTypeToC (CCString True)   = "const char*"
cTypeToC (CCString False)  = "char*"
cTypeToC (CPtr _)          = "void*"

cTypeToHs :: CType -> String
cTypeToHs CVoid            = "()"
cTypeToHs (CPrim _ hsTy)   = hsTy
cTypeToHs (CCString _)     = "CString"
cTypeToHs (CPtr _)         = "Ptr ()"
