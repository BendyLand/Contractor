{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleInstances #-}

module Main where

import qualified Data.Map.Strict as M
import Data.Typeable
import Data.IORef
import Control.Monad.Reader
import Foreign.C.String (CString, peekCString, newCString)

type TypeName = String
type VariantName = String
type FunctionName = String

data Variant = forall a. Typeable a => Variant a

data TypeRegistry = TypeRegistry
  { types :: M.Map TypeName [VariantName]
  , instances :: M.Map (TypeName, VariantName) Variant
  , functions :: M.Map FunctionName (Variant -> IO Int)
  }

type AppM = ReaderT (IORef TypeRegistry) IO

data Role = Admin | User | Guest deriving (Show, Typeable)

-- Extendible variant lookup
lookupVariant :: TypeName -> VariantName -> Either String Variant
lookupVariant "Role" "User"  = Right (Variant User)
lookupVariant "Role" "Admin" = Right (Variant Admin)
lookupVariant "Role" "Guest" = Right (Variant Guest)
lookupVariant t v            = Left $ "Unknown variant: " ++ t ++ "/" ++ v

-- Extendible function lookup
lookupFunction :: String -> Either String (Variant -> IO Int)
lookupFunction "runUser" = Right runUser
lookupFunction f         = Left $ "Unknown function: " ++ f

registerData :: TypeName -> AppM ()
registerData tn = do
  ref <- ask
  liftIO $ modifyIORef' ref $ \r ->
    r { types = M.insertWith (++) tn [] (types r) }

registerTypesToData :: TypeName -> [VariantName] -> AppM ()
registerTypesToData tn vns = do
  ref <- ask
  liftIO $ modifyIORef' ref $ \r ->
    r { types = M.adjust (++ vns) tn (types r) }

registerInstance :: TypeName -> VariantName -> Variant -> AppM ()
registerInstance tn vn inst = do
  ref <- ask
  liftIO $ modifyIORef' ref $ \r ->
    r { instances = M.insert (tn, vn) inst (instances r) }

registerDataRestrictedFunction :: FunctionName -> (Variant -> IO Int) -> AppM ()
registerDataRestrictedFunction fn f = do
  ref <- ask
  liftIO $ modifyIORef' ref $ \r ->
    r { functions = M.insert fn f (functions r) }

callRestrictedFunction :: FunctionName -> TypeName -> VariantName -> AppM Int
callRestrictedFunction fn tn vn = do
  ref <- ask
  reg <- liftIO $ readIORef ref
  case (M.lookup (tn, vn) (instances reg), M.lookup fn (functions reg)) of
    (Just variant, Just f) -> liftIO (f variant)
    _ -> return 3  -- not found

runUser :: Variant -> IO Int
runUser (Variant a) = case cast a :: Maybe Role of
  -- Placeholder for real logic. Branch exit codes are:
  Just User  -> return 0 -- success
  Just _     -> return 2 -- wrong role
  Nothing    -> return 1 -- invalid type

-- Main disposable entry point
run_type_check :: CString -> CString -> CString -> IO Int
run_type_check cfn ctn cvn = do
  fn <- peekCString cfn
  tn <- peekCString ctn
  vn <- peekCString cvn
  ref <- newIORef $ TypeRegistry M.empty M.empty M.empty
  success <- runReaderT (setupRegistry fn tn vn) ref
  if not success
    then return 1  
    else runReaderT (callRestrictedFunction fn tn vn) ref

-- Setup function that registers everything needed
setupRegistry :: FunctionName -> TypeName -> VariantName -> AppM Bool
setupRegistry fn tn vn = do
  registerData tn
  registerTypesToData tn [vn]
  let variantResult = lookupVariant tn vn
      funcResult    = lookupFunction fn
  case (variantResult, funcResult) of
    (Right variant, Right f) -> do
      registerInstance tn vn variant
      registerDataRestrictedFunction fn f
      return True
    _ -> return False

foreign export ccall run_type_check
  :: CString -> CString -> CString -> IO Int

main :: IO ()
main = do
  cfn <- newCString "runUser"
  ctn <- newCString "Role"
  cvn <- newCString "User"
  rc <- run_type_check cfn ctn cvn
  putStrLn $ "Result code: " ++ show rc

