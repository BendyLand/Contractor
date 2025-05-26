module Main where

import Foreign.C.String (newCString)
import Contracts

main :: IO ()
main = do
  cfn <- newCString "runUser"
  ctn <- newCString "Role"
  cvn <- newCString "User"
  rc <- run_type_check cfn ctn cvn
  putStrLn $ "Result code: " ++ show rc

