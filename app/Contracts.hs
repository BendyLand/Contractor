module Contracts where

import qualified Data.Map.Strict as M
import Foreign.C.String (CString, peekCString)
import Data.IORef
import Control.Monad.Reader
import Variants
import Typing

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

-- Main disposable entry point
run_type_check :: CString -> CString -> CString -> IO Int
run_type_check cfn ctn cvn = do
  fn <- peekCString cfn
  tn <- peekCString ctn
  vn <- peekCString cvn
  ref <- newIORef $ TypeRegistry M.empty M.empty M.empty
  success <- runReaderT (setupRegistry fn tn vn) ref
  if not success
    then do
      putStrLn $ "[DEBUG] Registry setup failed for:\nFunction: " ++ fn ++ "\nType: " ++ tn ++ "\nVariant: " ++ vn ++ "\n"
      return 1  
    else runReaderT (callRestrictedFunction fn tn vn) ref

foreign export ccall run_type_check
  :: CString -> CString -> CString -> IO Int

