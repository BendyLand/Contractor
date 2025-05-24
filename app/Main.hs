{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleInstances #-}

module Main where

import qualified Data.Map.Strict as M
import Data.Typeable
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)

type TypeName = String
type VariantName = String
type FunctionName = String

data Variant = forall a. Typeable a => Variant a

data TypeRegistry = TypeRegistry
  { types :: M.Map TypeName [VariantName]
  , instances :: M.Map (TypeName, VariantName) Variant
  , functions :: M.Map FunctionName (Variant -> Either String String)
  }

{-# NOINLINE globalRegistry #-}
globalRegistry :: IORef TypeRegistry
globalRegistry = unsafePerformIO $ newIORef $ TypeRegistry M.empty M.empty M.empty

registerData :: TypeName -> IO ()
registerData tn = modifyIORef' globalRegistry $ \r ->
  r { types = M.insertWith (++) tn [] (types r) }

registerTypesToData :: TypeName -> [VariantName] -> IO ()
registerTypesToData tn vns = modifyIORef' globalRegistry $ \r ->
  r { types = M.adjust (++ vns) tn (types r) }

registerInstance :: TypeName -> VariantName -> Variant -> IO ()
registerInstance tn vn inst = modifyIORef' globalRegistry $ \r ->
  r { instances = M.insert (tn, vn) inst (instances r) }

registerDataRestrictedFunction :: FunctionName -> TypeName -> VariantName -> (Variant -> Either String String) -> IO ()
registerDataRestrictedFunction fn tn vn f = modifyIORef' globalRegistry $ \r ->
  r { functions = M.insert fn f (functions r) }

callRestrictedFunction :: FunctionName -> TypeName -> VariantName -> IO String
callRestrictedFunction fn tn vn = do
  reg <- readIORef globalRegistry
  case (M.lookup (tn, vn) (instances reg), M.lookup fn (functions reg)) of
    (Just variant, Just f) -> return $ either id id (f variant)
    _ -> return "Type or function not registered"

data Role = Admin | User | Guest deriving (Show, Typeable)

runUser :: Variant -> Either String String
runUser (Variant a) = case cast a :: Maybe Role of
  Just User -> Right "User logic run"
  Just _    -> Left "Incorrect role for runUser"
  Nothing   -> Left "Invalid variant type"

-- foreign export ccall register_data :: CString -> IO ()
-- foreign export ccall call_restricted_function :: CString -> CString -> CString -> IO CString

main :: IO ()
main = do
  registerData "Role"
  registerTypesToData "Role" ["Admin", "User", "Guest"]
  registerInstance "Role" "User" (Variant User)
  registerInstance "Role" "Admin" (Variant Admin)
  registerDataRestrictedFunction "runUser" "Role" "User" runUser

  putStrLn =<< callRestrictedFunction "runUser" "Role" "User"   -- ✅
  putStrLn =<< callRestrictedFunction "runUser" "Role" "Admin"  -- ❌

