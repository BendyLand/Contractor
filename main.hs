{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE FlexibleInstances #-}

import Data.Typeable (Typeable, eqT, (:~:)(Refl))
import Data.Maybe (fromMaybe)
import Text.Read (readMaybe)
import Foreign.C.String (CString, peekCString, newCString)
import Foreign.C.Types (CInt)

data Role = Admin | User | Guest deriving (Eq, Show, Read, Typeable)
data UserId = UID Int deriving (Eq)
data Session (r :: Role) = Session UserId
  deriving (Typeable)
deriving instance Typeable r => Typeable (Session r)

data SomeSession where
  MkSession :: Typeable r => Session r -> SomeSession

makeSession :: String -> Int -> Maybe SomeSession
makeSession roleStr uid =
  case readMaybe roleStr of
    Just Admin -> Just $ MkSession (Session (UID uid) :: Session 'Admin)
    Just User  -> Just $ MkSession (Session (UID uid) :: Session 'User)
    Just Guest -> Just $ MkSession (Session (UID uid) :: Session 'Guest)
    Nothing    -> Nothing

parseSession :: String -> Int -> Maybe SomeSession
parseSession roleStr uid =
  case readMaybe roleStr of
    Just Admin -> Just $ MkSession (Session (UID uid) :: Session 'Admin)
    Just User  -> Just $ MkSession (Session (UID uid) :: Session 'User)
    Just Guest -> Just $ MkSession (Session (UID uid) :: Session 'Guest)
    Nothing    -> Nothing

-- Admin Section
adminAction :: Session 'Admin -> String
adminAction _ = "Admin panel accessed"

testAdmin :: forall r. Typeable r => Session r -> Maybe (Session 'Admin)
testAdmin s@(Session _) =
  case eqT @r @'Admin of
    Just Refl -> Just s
    Nothing   -> Nothing

runAdmin :: SomeSession -> String
runAdmin (MkSession s) =
  case testAdmin s of
    Just adminSession -> adminAction adminSession
    Nothing           -> error "Permission denied: not an Admin"

-- User Section
testUser :: forall r. Typeable r => Session r -> Maybe (Session 'User)
testUser s@(Session _) =
  case eqT @r @'User of
    Just Refl -> Just s
    Nothing   -> Nothing

userAction :: Session 'User -> UserId -> Maybe String
userAction (Session uid1) uid2
  | uid1 == uid2 = Just "Your profile info..."
  | uid1 /= uid2 = Just "Permission denied: incorrect user id"
  | otherwise    = Nothing

runUser :: SomeSession -> Int -> String
runUser (MkSession s) n =
  case testUser s of
    Just userSession -> fromMaybe "Unknown error occurred" (userAction userSession (UID n))
    Nothing          -> "Permission denied: not a User"

main :: IO ()
main = do
  let maybeSession = makeSession "User" 1
  case maybeSession of
    Just ss -> putStrLn $ runUser ss 1
    Nothing -> putStrLn "Invalid role provided"

