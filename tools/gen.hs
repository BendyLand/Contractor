{-# LANGUAGE OverloadedStrings #-}

module Main where

import System.Environment (getArgs)
import System.IO (readFile)
import Data.List (isPrefixOf, isInfixOf, intercalate, intersperse)
import Data.Char (isAlphaNum, isSpace)
import Data.Maybe
import Control.Monad (forM_)
import Data.List.Split (splitOn)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [file] -> do
      content <- readFile file
      let linesOfFile = lines content
          rawLines = filter isTopLevelFunctionDecl (lines content)
          decls = map parseFunctionSignature rawLines
      let blocks = generateFFIBlock decls
      let generatedCode = unlines blocks  -- from your FFI block
      appendFile "app/Variants.hs" ("\n-- AUTO-GENERATED SECTION\n" ++ generatedCode)
    _ -> putStrLn "Usage: ./gen <c_file>"

cTypeToHs :: String -> String
cTypeToHs t =
  case normalize t of
    "int"           -> "CInt"
    "char"          -> "CChar"
    "long"          -> "CLong"
    "float"         -> "CFloat"
    "double"        -> "CDouble"
    "void"          -> "()"
    "unsigned int"  -> "CUInt"
    "unsigned char" -> "CUChar"
    "unsigned long" -> "CULong"
    "bool"          -> "CBool"
    "char*"         -> "CString"
    "const char*"   -> "CString"
    ""              -> error "Empty C type string in cTypeToHs"
    other           -> error $ "Unrecognized C type: " ++ show other
  where
    normalize = unwords . filter (not . (`elem` ["const", "static"])) . words

primitives :: [String]
primitives =
  [ "void", "char", "short", "int", "long", "float", "double"
  , "unsigned char", "unsigned short", "unsigned int", "unsigned long"
  , "signed char", "signed short", "signed int", "signed long", "static"
  , "bool" -- stdbool.h
  ]

isTopLevelFunctionDecl :: String -> Bool
isTopLevelFunctionDecl l =
  let line = trim l
  in  any (`isPrefixOf` line) primitives &&
      "(" `isInfixOf` line &&
      not ("main" `isInfixOf` line) &&
      not ("extern" `isInfixOf` line) &&
      not ("=" `isInfixOf` line) &&
      not (";" `isInfixOf` line) 

-- Extract the function name from lines like: "int foo(...)" or "int foo(...) {"
extractFunctionName :: String -> String
extractFunctionName line =
  let tokens = words line
      afterInt = drop 1 tokens  -- Skip the "int"
      nameAndRest = head afterInt
      nameOnly = takeWhile (/= '(') nameAndRest
  in nameOnly

generateFFIBlock :: [(String, [(String, String)])] -> [String]
generateFFIBlock fns =
  [ "-- Foreign imports" ]
  ++ [ "foreign import ccall \"" ++ fn ++ "\" " ++ fn ++ " :: "
       ++ unwords (map ((++ " -> ") . cTypeToHs . fst) args) ++ "IO CInt"
     | (fn, args) <- fns ]
  ++ [ ""
     , "-- Lookup function table"
     , "lookupFunction :: String -> Either String (Variant -> Maybe String -> IO CInt)"
     ]
  ++ [ "lookupFunction \"" ++ fn ++ "\" = Right " ++ handlerAdapter fn args
     | (fn, args) <- fns ]
  ++ [ "lookupFunction f = Left $ \"Unknown function: \" ++ f"
     , ""
     , "-- Function argument type table"
     , "argTypesForFunction :: M.Map String [String]"
     , "argTypesForFunction = M.fromList [" ]
  ++ [ intercalate ",\n"
     [ "    (\"" ++ fn ++ "\", " ++ show (map fst args) ++ ")" 
     | (fn, args) <- fns ]
   ]
  ++ [ "  ]"
     , ""
     , "-- Handlers"
     ]
  ++ concatMap handlerBlock fns
  where
    handlerAdapter fn args
      | null args = "(\\v _ -> " ++ fn ++ "Handler v)"
      | otherwise = "(\\v j -> case j of Just js -> " ++ fn ++ "Handler v js; Nothing -> return 3)"
    fallback fn = if null (lookupArgs fn)
                    then fn ++ "Handler v"
                    else "return 3"
    lookupArgs fn = fromMaybe [] (lookup fn fns)
    handlerBlock (fn, []) =
      [ fn ++ "Handler :: Variant -> IO CInt"
      , fn ++ "Handler (Variant a) ="
      , "  case cast a :: Maybe Role of"
      , "    Just role -> do"
      , "      allowed <- hasPermission role []"
      , "      if allowed"
      , "        then " ++ fn
      , "        else return 2"
      , "    Nothing -> return 1"
      , ""
      ]
    handlerBlock (fn, args) =
      let
        argNames    = zipWith (\i _ -> "arg" ++ show i) [1..] args
        castNames   = zipWith (\n (t, _) -> "fromDynamic " ++ n ++ " :: Maybe " ++ cTypeToHs t) argNames args
        argPattern  = "[" ++ intercalate ", " argNames ++ "]"
        varNames    = [ "x" ++ show i | i <- [1..length args] ]
        castTuple   = "(" ++ intercalate ", " castNames ++ ")"
        matchTuple  = "(" ++ intercalate ", " (map ("Just " ++) varNames) ++ ")"
        callArgs    = unwords varNames
        castCases   =
          [ "              case " ++ castTuple ++ " of"
          , "                " ++ matchTuple ++ " -> " ++ fn ++ " " ++ callArgs
          , "                _ -> do putStrLn \"[DEBUG] Dynamic cast failed\"; return 6"
          ]
      
      in
      [ fn ++ "Handler :: Variant -> String -> IO CInt"
      , fn ++ "Handler (Variant a) jsonArgs ="
      , "  case cast a :: Maybe Role of"
      , "    Just role -> do"
      , "      allowed <- hasPermission role []"
      , "      if allowed then"
      , "        case M.lookup \"" ++ fn ++ "\" argTypesForFunction of"
      , "          Just tys -> case decodeArgsByType tys jsonArgs of"
      , "            Right values -> case values of"
      , "              " ++ argPattern ++ " -> do"
      ] ++
      map ("                " ++) castCases ++
      [ "              _ -> do putStrLn \"[DEBUG] Arity mismatch\"; return 4"
      , "            Left err -> do putStrLn $ \"[DEBUG] JSON decode error: \" ++ err; return 4"
      , "          Nothing -> return 5"
      , "      else return 2"
      , "    Nothing -> return 1"
      , ""
      ]

-- Trims whitespace from both ends
trim :: String -> String
trim = f . f
  where f = reverse . dropWhile isSpace

-- parseFunctionSignature :: String -> (String, [(String, String)])
-- parseFunctionSignature line =
--   let (beforeParen, afterParen) = break (== '(') line
--       returnType = trim $ unwords $ init $ words beforeParen
--       name = trim $ last $ words beforeParen
--       paramList = takeWhile (/= ')') (drop 1 afterParen)
--       params = filter (not . null) . map trim $ splitOn "," paramList
--       splitParam p =
--         let ws = words p
--         in case ws of
--              []      -> Nothing
--              [_]     -> Nothing  -- malformed, like just "a"
--              _       -> Just (unwords (init ws), last ws)  -- (type, name)
--   in (name, map (\(Just x) -> x) $ filter (/= Nothing) (map splitParam params))


parseFunctionSignature :: String -> (String, [(String, String)])
parseFunctionSignature line =
  let
    (beforeParen, afterParen) = break (== '(') line
    returnType = trim $ unwords $ init $ words beforeParen
    name = trim $ last $ words beforeParen
    paramList = takeWhile (/= ')') (drop 1 afterParen)
    params = filter (not . null) . map trim $ splitOn "," paramList
    splitParam p =
      let ws = words p
      in case ws of
           [] -> Nothing
           _  -> Just (unwords $ init ws, last ws)
    parsedParams = mapMaybe splitParam params
  in
    (name, parsedParams)

argTypesForFunction :: String -> Maybe [String]
argTypesForFunction "add" = Just ["int", "int"]
argTypesForFunction "pushToProd" = Just []
argTypesForFunction "commitChanges" = Just []
argTypesForFunction _ = Nothing


