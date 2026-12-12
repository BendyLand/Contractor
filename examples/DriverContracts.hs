-- @header driver.h
module DriverContracts where

import Control.Concurrent.STM
import Control.Monad (forM_, when)
import qualified Data.Map.Strict as M
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

data Role = Junior | Engineer | Lead
  deriving (Eq, Ord, Show)

data Lifecycle
  = Unauthenticated
  | Authenticated Role
  | Closed
  deriving (Eq, Show)

data HandleInfo = HandleInfo
  { deviceName :: !String
  , lifecycle  :: !Lifecycle
  } deriving (Eq, Show)

world :: TVar (M.Map CInt HandleInfo)
world = unsafePerformIO (newTVarIO M.empty)
{-# NOINLINE world #-}

violation :: String -> IO ()
violation msg = hPutStrLn stderr ("  [CONTRACT VIOLATION] " ++ msg)

decodeRole :: CInt -> Maybe Role
decodeRole 0 = Just Junior
decodeRole 1 = Just Engineer
decodeRole 2 = Just Lead
decodeRole _ = Nothing

-- Track newly opened handles as Unauthenticated
wrap_dev_open :: (CString -> IO CInt) -> CString -> IO CInt
wrap_dev_open real cName = do
  name <- peekCString cName
  h <- real cName
  when (h >= 0) $
    atomically $ modifyTVar' world $
      M.insert h (HandleInfo name Unauthenticated)
  return h

-- Transition handle state when authenticated with a valid role token
wrap_dev_auth :: (CInt -> CInt -> IO CInt) -> CInt -> CInt -> IO CInt
wrap_dev_auth real h token = do
  handles <- readTVarIO world
  case (M.lookup h handles, decodeRole token) of
    (Nothing, _) -> do
      violation ("dev_auth on unknown handle " ++ show h)
      return (-1)
    (Just info, _) | lifecycle info == Closed -> do
      violation ("dev_auth on closed handle " ++ show h)
      return (-1)
    (_, Nothing) -> do
      violation ("dev_auth given invalid role token " ++ show token)
      return (-1)
    (Just info, Just role) -> do
      rc <- real h token
      when (rc == 0) $
        atomically $ modifyTVar' world $
          M.insert h (info { lifecycle = Authenticated role })
      return rc

-- Enforce typestate + role-dependent sector bounds before allowing C flash write
wrap_dev_write :: (CInt -> CUInt -> CInt -> IO CInt) -> CInt -> CUInt -> CInt -> IO CInt
wrap_dev_write real h sector val = do
  handles <- readTVarIO world
  case M.lookup h handles of
    Nothing -> do
      violation ("dev_write on unknown handle " ++ show h)
      return (-1)
    Just info ->
      case lifecycle info of
        Closed -> do
          violation ("use-after-close on handle " ++ show h ++ " (" ++ deviceName info ++ ")")
          return (-1)
        Unauthenticated -> do
          violation ("dev_write before dev_auth on handle " ++ show h ++ " (" ++ deviceName info ++ ")")
          return (-1)
        Authenticated Junior -> do
          violation "Junior role is read-only and cannot call dev_write"
          return (-1)
        Authenticated Engineer | sector < 0x1000 -> do
          violation ("Engineer cannot write bootloader sector < 0x1000 (got " ++ show sector ++ ")")
          return (-1)
        Authenticated _ ->
          real h sector val

-- Mark handle Closed (and catch double-close)
wrap_dev_close :: (CInt -> IO ()) -> CInt -> IO ()
wrap_dev_close real h = do
  handles <- readTVarIO world
  case M.lookup h handles of
    Nothing ->
      violation ("dev_close on unknown handle " ++ show h)
    Just info | lifecycle info == Closed ->
      violation ("double-close on handle " ++ show h ++ " (" ++ deviceName info ++ ")")
    Just info -> do
      real h
      atomically $ modifyTVar' world $
        M.insert h (info { lifecycle = Closed })

-- Automatic completeness check at process exit
onExit :: IO ()
onExit = do
  handles <- readTVarIO world
  let leaked = [ (h, info) | (h, info) <- M.toList handles, lifecycle info /= Closed ]
  forM_ leaked $ \(h, info) ->
    violation $ "Resource leak at exit: handle " ++ show h
             ++ " ('" ++ deviceName info ++ "') left in state " ++ show (lifecycle info)
