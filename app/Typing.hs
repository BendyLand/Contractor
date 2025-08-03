{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleInstances #-}

module Typing where

import qualified Data.Map.Strict as M
import Data.Typeable
import Data.IORef
import Foreign.C.Types (CInt, CDouble, CFloat)
import Control.Monad.Reader
import Data.Maybe (fromMaybe)
import Control.Monad (zipWithM)
import Data.Dynamic
import Data.Aeson (eitherDecode, FromJSON)
import Data.Aeson.Types (fromJSON, parseMaybe, Value, Result(..))
import qualified Data.ByteString.Lazy.Char8 as BL

type TypeName = String
type VariantName = String
type FunctionName = String

data Variant = forall a. Typeable a => Variant a

data TypeRegistry = TypeRegistry
  { types :: M.Map TypeName [VariantName]
  , instances :: M.Map (TypeName, VariantName) Variant
  , functions :: M.Map FunctionName (Variant -> IO CInt)
  }

type AppM = ReaderT (IORef TypeRegistry) IO

appliedWith :: (Variant -> Maybe String -> IO CInt) -> Maybe String -> (Variant -> IO CInt)
appliedWith f args = (`f` args) 

decodeIntArgs :: String -> Either String [CInt]
decodeIntArgs s = fmap (map fromIntegral) (eitherDecode (BL.pack s) :: Either String [Int])

decodeStringArgs :: String -> Either String [String]
decodeStringArgs s = eitherDecode (BL.pack s) :: Either String [String]

decodeBoolArgs :: String -> Either String [Bool]
decodeBoolArgs s = eitherDecode (BL.pack s) :: Either String [Bool]

decodeDoubleArgs :: String -> Either String [CDouble]
decodeDoubleArgs s = fmap (map realToFrac) (eitherDecode (BL.pack s) :: Either String [Double])

type CType = String  -- e.g., "int", "char*", "bool", etc.
decodeArgsByType :: [CType] -> String -> Either String [Dynamic]
decodeArgsByType ctypes jsonStr = do
  vals <- eitherDecode (BL.pack jsonStr) :: Either String [Value]
  if length vals /= length ctypes
    then Left "Arity mismatch between provided JSON args and expected types"
    else zipWithM decodeSingle ctypes vals
  where
    decodeSingle :: CType -> Value -> Either String Dynamic
    decodeSingle "int"          v = wrap (fromJSON v :: Result Int) (fromIntegral :: Int -> CInt)
    decodeSingle "char*"        v = wrap (fromJSON v :: Result String) id
    decodeSingle "const char*"  v = wrap (fromJSON v :: Result String) id
    decodeSingle "bool"         v = wrap (fromJSON v :: Result Bool) id
    decodeSingle "double"       v = wrap (fromJSON v :: Result Double) (realToFrac :: Double -> CDouble)
    decodeSingle "float"        v = wrap (fromJSON v :: Result Float)  (realToFrac :: Float -> CFloat)
    decodeSingle other          _ = Left $ "Unsupported C type: " ++ other

    wrap :: (FromJSON a, Typeable b) => Result a -> (a -> b) -> Either String Dynamic
    wrap (Success x) f = Right (toDyn (f x))
    wrap (Error e)   _ = Left e


