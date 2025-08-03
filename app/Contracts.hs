module Contracts where

import qualified Data.Map.Strict as M
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt(..))
import Data.IORef
import Control.Monad.Reader
import Variants
import Typing
import Foreign.Ptr (nullPtr)

peekCStringMaybe :: CString -> IO (Maybe String)
peekCStringMaybe ptr
  | ptr == nullPtr = return Nothing
  | otherwise      = Just <$> peekCString ptr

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

registerDataRestrictedFunction :: FunctionName -> (Variant -> IO CInt) -> AppM ()
registerDataRestrictedFunction fn f = do
  ref <- ask
  liftIO $ modifyIORef' ref $ \r ->
    r { functions = M.insert fn f (functions r) }

callRestrictedFunction :: FunctionName -> TypeName -> VariantName -> AppM CInt
callRestrictedFunction fn tn vn = do
  ref <- ask
  reg <- liftIO $ readIORef ref
  case (M.lookup (tn, vn) (instances reg), M.lookup fn (functions reg)) of
    (Just variant, Just f) -> liftIO (f variant)
    _ -> return 3  -- not found

callRestrictedFunctionWithArgs :: String -> String -> String -> Maybe String -> AppM CInt
callRestrictedFunctionWithArgs fn typeName variantName args = do
  case lookupVariant typeName variantName of
    Left err -> liftIO $ do
      putStrLn $ "[DEBUG] Failed to resolve variant: " ++ err
      return 5
    Right variant -> do
      case lookupFunction fn of
        Right handler ->
          liftIO $ handler variant args
        Left errMsg -> liftIO $ do
          putStrLn $ "[DEBUG] " ++ errMsg
          return 6

-- Setup function that registers everything needed
setupRegistry :: FunctionName -> TypeName -> VariantName -> Maybe String -> AppM Bool
setupRegistry fn tn vn args = do
  registerData tn
  registerTypesToData tn [vn]
  let variantResult = lookupVariant tn vn
      funcResult    = lookupFunction fn
  case (variantResult, funcResult) of
    (Right variant, Right f) -> do
      registerInstance tn vn variant
      registerDataRestrictedFunction fn (f `appliedWith` args)
      return True
    _ -> return False

-- Main type check entry point
run_type_check :: CString -> CString -> CString -> CString -> IO CInt
run_type_check cfn ctn cvn cargs = do
  fn    <- peekCString cfn
  tn    <- peekCString ctn
  vn    <- peekCString cvn
  mArgs  <- peekCStringMaybe cargs
  ref   <- newIORef $ TypeRegistry M.empty M.empty M.empty
  success <- runReaderT (setupRegistry fn tn vn mArgs) ref
  if not success
    then do
      putStrLn $ "[DEBUG] Registry setup failed for:\nFunction: " ++ fn ++ "\nType: " ++ tn ++ "\nVariant: " ++ vn ++ "\n"
      return 1  
    else runReaderT (callRestrictedFunctionWithArgs fn tn vn mArgs) ref

foreign export ccall run_type_check
  :: CString -> CString -> CString -> CString -> IO CInt

