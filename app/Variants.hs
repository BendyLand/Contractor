module Variants where

import Typing
import Foreign.C.Types
import Data.Typeable
import qualified Data.Map.Strict as M
import Data.Dynamic

-- Common type to hold the different possible specific types
data Role = Lead | Engineer | Junior
  deriving (Show, Typeable, Eq)

-- Extendible variant lookup
-- lookupVariant :: <common_type> -> <specific_type> -> Either String Variant
lookupVariant :: TypeName -> VariantName -> Either String Variant
lookupVariant "Role" "Lead"     = Right (Variant Lead)
lookupVariant "Role" "Engineer" = Right (Variant Engineer)
lookupVariant "Role" "Junior"   = Right (Variant Junior)
lookupVariant t v               = Left $ "Unknown variant: " ++ t ++ "/" ++ v

-- Any helpers you might need.
hasPermission :: Role -> [Role] -> IO Bool
hasPermission actual allowed =
  if actual `elem` allowed
    then return True
    else return False

-- AUTO-GENERATED SECTION
-- Foreign imports
foreign import ccall "commitChanges" commitChanges :: IO CInt
foreign import ccall "pushToProd" pushToProd :: IO CInt
foreign import ccall "add" add :: CInt ->  CInt -> IO CInt

-- Lookup function table
lookupFunction :: String -> Either String (Variant -> Maybe String -> IO CInt)
lookupFunction "commitChanges" = Right (\v _ -> commitChangesHandler v)
lookupFunction "pushToProd" = Right (\v _ -> pushToProdHandler v)
lookupFunction "add" = Right (\v j -> case j of Just js -> addHandler v js; Nothing -> return 3)
lookupFunction f = Left $ "Unknown function: " ++ f

-- Function argument type table
argTypesForFunction :: M.Map String [String]
argTypesForFunction = M.fromList [
    ("commitChanges", []),
    ("pushToProd", []),
    ("add", ["int","int"])
  ]

-- Handlers
commitChangesHandler :: Variant -> IO CInt
commitChangesHandler (Variant a) =
  case cast a :: Maybe Role of
    Just role -> do
      allowed <- hasPermission role []
      if allowed
        then commitChanges
        else return 2
    Nothing -> return 1

pushToProdHandler :: Variant -> IO CInt
pushToProdHandler (Variant a) =
  case cast a :: Maybe Role of
    Just role -> do
      allowed <- hasPermission role [Lead, Engineer]
      if allowed
        then pushToProd
        else return 2
    Nothing -> return 1

addHandler :: Variant -> String -> IO CInt
addHandler (Variant a) jsonArgs =
  case cast a :: Maybe Role of
    Just role -> do
      allowed <- hasPermission role [Lead]
      if allowed then
        case M.lookup "add" argTypesForFunction of
          Just tys -> case decodeArgsByType tys jsonArgs of
            Right values -> case values of
              [arg1, arg2] -> do
                              case (fromDynamic arg1 :: Maybe CInt, fromDynamic arg2 :: Maybe CInt) of
                                (Just x1, Just x2) -> add x1 x2
                                _ -> do putStrLn "[DEBUG] Dynamic cast failed"; return 6
              _ -> do putStrLn "[DEBUG] Arity mismatch"; return 4
            Left err -> do putStrLn $ "[DEBUG] JSON decode error: " ++ err; return 4
          Nothing -> return 5
      else return 2
    Nothing -> return 1

