{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleInstances #-}

module Typing where

import qualified Data.Map.Strict as M
import Data.Typeable
import Data.IORef
import Control.Monad.Reader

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


