module Variants where

import Data.Typeable
import Typing

data Role = Admin | User | Guest
  deriving (Show, Typeable)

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

-- Function implementation(s)
runUser :: Variant -> IO Int
runUser (Variant a) = case cast a :: Maybe Role of
  -- Placeholder for real logic. Branch exit codes are:
  Just User  -> return 0 -- success
  Just _     -> return 2 -- wrong role
  Nothing    -> return 1 -- invalid type

