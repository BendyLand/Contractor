module Variants where

import Data.Typeable
import System.Process (callCommand)
import Typing

data Role = Lead | Engineer | Junior
  deriving (Show, Typeable, Eq)

-- Extendible variant lookup
lookupVariant :: TypeName -> VariantName -> Either String Variant
lookupVariant "Role" "Lead"  = Right (Variant Lead)
lookupVariant "Role" "Engineer" = Right (Variant Engineer)
lookupVariant "Role" "Junior" = Right (Variant Junior)
lookupVariant t v            = Left $ "Unknown variant: " ++ t ++ "/" ++ v

-- Extendible function lookup
lookupFunction :: String -> Either String (Variant -> IO Int)
lookupFunction "commitChanges" = Right commitChanges
lookupFunction f         = Left $ "Unknown function: " ++ f

-- Function implementation(s)
checkPermission :: Role -> [Role] -> IO Int
checkPermission actual allowed =
  if actual `elem` allowed
    then return 0
    else return 2

hasPermission :: Role -> [Role] -> IO Bool
hasPermission actual allowed =
  if actual `elem` allowed
    then return True
    else return False

commitChanges :: Variant -> IO Int
commitChanges (Variant a) =
  case cast a :: Maybe Role of
    Just role -> do
      allowed <- hasPermission role [Engineer, Lead]
      if allowed
        then do
          callCommand "git add .; git commit -m \"Update git commits from Contractor!\"; git log;"
          return 0
        else return 2
    Nothing -> return 1

pushToProd :: Variant -> IO Int
pushToProd (Variant a) =
  case cast a :: Maybe Role of
    Just role -> do
      allowed <- hasPermission role [Lead]
      if allowed
        then do
          -- Simulate deploy (e.g., ping a service or print something)
          callCommand "curl -s https://github.com/BendyLand > /dev/null"
          return 0
        else return 2
    Nothing -> return 1

