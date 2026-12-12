module Contractor.CParser
  ( parseCDeclarations
  ) where

import Contractor.Types
import Data.Char (isAlpha, isAlphaNum, isSpace, toLower)
import Data.Either (partitionEithers)
import Data.List (dropWhileEnd, isPrefixOf, nubBy)

-- | Parse linkable top-level C function declarations/definitions from a .h or .c file.
-- Returns (parsed declarations deduplicated by name, non-fatal skipped messages).
parseCDeclarations :: String -> ([CFuncDecl], [String])
parseCDeclarations src =
  let noComments = stripCommentsAndPreproc src
      stmts      = extractTopLevelPrototypes noComments
      results    = map parseCandidate stmts
      (skips, declsList) = partitionEithers results
      decls      = nubBy (\a b -> funcName a == funcName b) (concat declsList)
  in (decls, filter (not . null) skips)

-- | Remove // comments, /* ... */ comments, and # preprocessor directives (including \ continuations).
stripCommentsAndPreproc :: String -> String
stripCommentsAndPreproc = go True
  where
    go _ [] = []
    -- Line comment
    go _ ('/' : '/' : rest) =
      let after = dropWhile (/= '\n') rest
      in go True after
    -- Block comment
    go atLineStart ('/' : '*' : rest) =
      ' ' : go atLineStart (skipBlockComment rest)
    -- String literal (keep minimal placeholder, don't confuse braces/comments inside)
    go _ ('"' : rest) =
      '"' : skipStringLiteral rest
    -- Preprocessor directive at start of line
    go True (c : rest)
      | c == '#'  = go True (skipPreproc rest)
      | c == '\n' = '\n' : go True rest
      | isSpace c = c : go True rest
      | otherwise = c : go False rest
    go False ('\n' : rest) = '\n' : go True rest
    go False (c : rest)    = c : go False rest

    skipBlockComment [] = []
    skipBlockComment ('*' : '/' : r) = r
    skipBlockComment ('\n' : r)      = '\n' : skipBlockComment r
    skipBlockComment (_ : r)         = skipBlockComment r

    skipPreproc [] = []
    skipPreproc ('\\' : '\n' : r) = skipPreproc r
    skipPreproc ('\\' : '\r' : '\n' : r) = skipPreproc r
    skipPreproc ('\n' : r) = r
    skipPreproc (_ : r) = skipPreproc r

    skipStringLiteral [] = []
    skipStringLiteral ('\\' : x : r) = '\\' : x : skipStringLiteral r
    skipStringLiteral ('"' : r) = '"' : go False r
    skipStringLiteral (x : r) = x : skipStringLiteral r

-- | Extract top-level statements ending in ';' or function headers preceding '{ ... }'.
extractTopLevelPrototypes :: String -> [String]
extractTopLevelPrototypes = go (0 :: Int) (0 :: Int) ""
  where
    go _ _ acc [] =
      let s = trim acc in [s | not (null s)]
    go braceDepth parenDepth acc (c : rest)
      | braceDepth > 0 =
          case c of
            '{' -> go (braceDepth + 1) parenDepth "" rest
            '}' -> go (braceDepth - 1) parenDepth "" rest
            _   -> go braceDepth parenDepth "" rest
      | otherwise =
          case c of
            '(' -> go 0 (parenDepth + 1) (c : acc) rest
            ')' -> go 0 (max 0 (parenDepth - 1)) (c : acc) rest
            ';' | parenDepth == 0 ->
                  let s = trim (reverse acc)
                  in (if null s then id else (s :)) (go 0 0 "" rest)
            '{' | parenDepth == 0 ->
                  let s = trim (reverse acc)
                      keep = looksLikeFuncHeader s
                  in (if keep then (s :) else id) (go 1 0 "" rest)
            _   -> go 0 parenDepth (c : acc) rest

    looksLikeFuncHeader s =
      not (null s)
      && '(' `elem` s
      && ')' `elem` s
      && not (any (`isKeywordPrefix` s) ["typedef", "struct", "union", "enum"])

isKeywordPrefix :: String -> String -> Bool
isKeywordPrefix kw s =
  case stripPrefixStr kw s of
    Just (c : _) -> not (isAlphaNum c || c == '_')
    Just []      -> True
    Nothing      -> False
  where
    stripPrefixStr p str
      | p `isPrefixOf` str = Just (drop (length p) str)
      | otherwise          = Nothing

-- | Parse a single candidate top-level statement.
-- Left "" means silently ignored (not a function); Left msg means skipped function with reason;
-- Right [decl] means parsed C function declaration.
parseCandidate :: String -> Either String [CFuncDecl]
parseCandidate raw =
  let stmt = stripAttributes (trim raw)
  in if shouldIgnore stmt
       then Left ""
       else case splitOutermostParens stmt of
              Nothing -> Left ""
              Just (beforeP, insideP, afterP)
                | not (null (trim afterP)) -> Left ""
                | otherwise ->
                    let retAndName = filter (`notElem` ["extern"]) (tokenizeC beforeP)
                    in if any (`elem` ["static", "inline", "__inline", "__inline__"]) retAndName
                         then Left "" -- internal linkage; not link-interceptable
                         else case unsnoc retAndName of
                                Nothing -> Left ""
                                Just (retToks, fnName)
                                  | null retToks -> Left ""
                                  | not (isValidCIdent fnName) -> Left ""
                                  | fnName == "main" -> Left ""
                                  | otherwise -> do
                                      retTy <- mapLeft (\e -> fnName ++ ": " ++ e) (parseCType True retToks)
                                      params <- mapLeft (\e -> fnName ++ ": " ++ e) (parseParamList insideP)
                                      Right [CFuncDecl fnName retTy params]
  where
    shouldIgnore s =
      null s
      || any (`isKeywordPrefix` s) ["typedef"]
      || '=' `elem` s
      || not ('(' `elem` s && ')' `elem` s)

    mapLeft f (Left e)  = Left (f e)
    mapLeft _ (Right x) = Right x

-- | Strip GCC/Clang __attribute__((...)) clauses.
stripAttributes :: String -> String
stripAttributes [] = []
stripAttributes s@(c : cs)
  | "__attribute__" `isPrefixOf` s =
      let rest = dropWhile isSpace (drop (length "__attribute__") s)
      in case rest of
           ('(' : r) -> stripAttributes (skipBalancedParens (1 :: Int) r)
           _         -> stripAttributes rest
  | otherwise = c : stripAttributes cs
  where
    skipBalancedParens _ [] = []
    skipBalancedParens 0 r  = r
    skipBalancedParens n ('(' : r) = skipBalancedParens (n + 1) r
    skipBalancedParens n (')' : r) = skipBalancedParens (n - 1) r
    skipBalancedParens n (_ : r)   = skipBalancedParens n r

splitOutermostParens :: String -> Maybe (String, String, String)
splitOutermostParens s =
  let (before, rest) = break (== '(') s
  in case rest of
       ('(' : afterOpen) ->
         case takeBalanced 0 "" afterOpen of
           Just (inside, afterClose) ->
             -- Reject function-pointer declarators like `int (*fp)(int)`
             case trim afterClose of
               ('(' : _) | '*' `elem` inside -> Nothing
               _                             -> Just (before, inside, afterClose)
           Nothing -> Nothing
       _ -> Nothing
  where
    takeBalanced :: Int -> String -> String -> Maybe (String, String)
    takeBalanced _ _ [] = Nothing
    takeBalanced 0 acc (')' : r) = Just (reverse acc, r)
    takeBalanced n acc ('(' : r) = takeBalanced (n + 1) ('(' : acc) r
    takeBalanced n acc (')' : r) = takeBalanced (n - 1) (')' : acc) r
    takeBalanced n acc (c : r)   = takeBalanced n (c : acc) r

parseParamList :: String -> Either String [CParam]
parseParamList raw =
  let trimmed = trim raw
  in if null trimmed || trimmed == "void"
       then Right []
       else
         let parts = map trim (splitTopCommas trimmed)
         in if "..." `elem` parts
              then Left "variadic (...) functions are not supported by FFI exports"
              else sequence (zipWith parseOneParam [0 :: Int ..] parts)

parseOneParam :: Int -> String -> Either String CParam
parseOneParam idx raw
  | "[" `isInfixStr` raw = Left "array declarator in parameter (use pointer syntax instead)"
  | "(" `isInfixStr` raw = Left "function-pointer parameter not supported yet"
  | otherwise =
      let toks = tokenizeC raw
      in case unsnoc toks of
           Nothing -> Left "empty parameter"
           Just (prefixToks, lastTok)
             | lastTok == "*" || isCTypeKeyword lastTok || null prefixToks -> do
                 ty <- parseCType False toks
                 Right (CParam ty ("arg" ++ show idx))
             | isValidCIdent lastTok -> do
                 ty <- parseCType False prefixToks
                 Right (CParam ty (sanitizeHsParam idx lastTok))
             | otherwise -> Left ("malformed parameter: " ++ raw)
  where
    isInfixStr needle hay = any (needle `isPrefixOf`) (tailsStr hay)
    tailsStr [] = [[]]
    tailsStr xs@(_ : rest) = xs : tailsStr rest

parseCType :: Bool -> [String] -> Either String CType
parseCType allowVoid rawToks =
  let toks = filter (`notElem` ["volatile", "restrict", "__restrict", "__restrict__", "register"]) rawToks
      hasStar = "*" `elem` toks
      noConstNoStar = filter (`notElem` ["const", "*"]) toks
  in if hasStar
       then
         let starCount = length (filter (== "*") toks)
             isConst   = "const" `elem` takeWhile (/= "*") toks
         in if starCount == 1 && noConstNoStar == ["char"]
              then Right (CCString isConst)
              else Right (CPtr (unwords toks))
       else
         case noConstNoStar of
           ["void"]
             | allowVoid -> Right CVoid
             | otherwise -> Left "non-pointer void parameter"
           ["int"]                              -> Right (CPrim "int" "CInt")
           ["signed"]                           -> Right (CPrim "int" "CInt")
           ["signed", "int"]                    -> Right (CPrim "int" "CInt")
           ["unsigned"]                         -> Right (CPrim "unsigned int" "CUInt")
           ["unsigned", "int"]                  -> Right (CPrim "unsigned int" "CUInt")
           ["short"]                            -> Right (CPrim "short" "CShort")
           ["short", "int"]                     -> Right (CPrim "short" "CShort")
           ["signed", "short"]                  -> Right (CPrim "short" "CShort")
           ["signed", "short", "int"]           -> Right (CPrim "short" "CShort")
           ["unsigned", "short"]                -> Right (CPrim "unsigned short" "CUShort")
           ["unsigned", "short", "int"]         -> Right (CPrim "unsigned short" "CUShort")
           ["long"]                             -> Right (CPrim "long" "CLong")
           ["long", "int"]                      -> Right (CPrim "long" "CLong")
           ["signed", "long"]                   -> Right (CPrim "long" "CLong")
           ["signed", "long", "int"]            -> Right (CPrim "long" "CLong")
           ["unsigned", "long"]                 -> Right (CPrim "unsigned long" "CULong")
           ["unsigned", "long", "int"]          -> Right (CPrim "unsigned long" "CULong")
           ["long", "long"]                     -> Right (CPrim "long long" "CLLong")
           ["long", "long", "int"]              -> Right (CPrim "long long" "CLLong")
           ["signed", "long", "long"]           -> Right (CPrim "long long" "CLLong")
           ["signed", "long", "long", "int"]    -> Right (CPrim "long long" "CLLong")
           ["unsigned", "long", "long"]         -> Right (CPrim "unsigned long long" "CULLong")
           ["unsigned", "long", "long", "int"]  -> Right (CPrim "unsigned long long" "CULLong")
           ["char"]                             -> Right (CPrim "char" "CChar")
           ["signed", "char"]                   -> Right (CPrim "signed char" "CSChar")
           ["unsigned", "char"]                 -> Right (CPrim "unsigned char" "CUChar")
           ["float"]                            -> Right (CPrim "float" "CFloat")
           ["double"]                           -> Right (CPrim "double" "CDouble")
           ["bool"]                             -> Right (CPrim "_Bool" "CBool")
           ["_Bool"]                            -> Right (CPrim "_Bool" "CBool")
           ["size_t"]                           -> Right (CPrim "size_t" "CSize")
           ["ssize_t"]                          -> Right (CPrim "ssize_t" "CSsize")
           ["intptr_t"]                         -> Right (CPrim "intptr_t" "CIntPtr")
           ["uintptr_t"]                        -> Right (CPrim "uintptr_t" "CUIntPtr")
           ["ptrdiff_t"]                        -> Right (CPrim "ptrdiff_t" "CPtrdiff")
           ["int8_t"]                           -> Right (CPrim "int8_t" "Int8")
           ["int16_t"]                          -> Right (CPrim "int16_t" "Int16")
           ["int32_t"]                          -> Right (CPrim "int32_t" "Int32")
           ["int64_t"]                          -> Right (CPrim "int64_t" "Int64")
           ["uint8_t"]                          -> Right (CPrim "uint8_t" "Word8")
           ["uint16_t"]                         -> Right (CPrim "uint16_t" "Word16")
           ["uint32_t"]                         -> Right (CPrim "uint32_t" "Word32")
           ["uint64_t"]                         -> Right (CPrim "uint64_t" "Word64")
           ["enum", _]                          -> Right (CPrim "int" "CInt")
           other -> Left ("unsupported by-value C type '" ++ unwords other ++ "'")

-- | Tokenize a C type/declarator fragment, isolating '*' as standalone tokens.
tokenizeC :: String -> [String]
tokenizeC = words . concatMap expandStar
  where
    expandStar '*' = " * "
    expandStar c   = [c]

splitTopCommas :: String -> [String]
splitTopCommas = go (0 :: Int) ""
  where
    go _ acc [] = [reverse acc]
    go 0 acc (',' : r) = reverse acc : go 0 "" r
    go n acc ('(' : r) = go (n + 1) ('(' : acc) r
    go n acc (')' : r) = go (max 0 (n - 1)) (')' : acc) r
    go n acc (c : r)   = go n (c : acc) r

isValidCIdent :: String -> Bool
isValidCIdent [] = False
isValidCIdent (c : cs) =
  (isAlpha c || c == '_') && all (\x -> isAlphaNum x || x == '_') cs

isCTypeKeyword :: String -> Bool
isCTypeKeyword t =
  t `elem`
    [ "void", "char", "short", "int", "long", "float", "double"
    , "signed", "unsigned", "bool", "_Bool", "const", "volatile", "restrict"
    , "struct", "union", "enum"
    , "size_t", "ssize_t", "intptr_t", "uintptr_t", "ptrdiff_t"
    , "int8_t", "int16_t", "int32_t", "int64_t"
    , "uint8_t", "uint16_t", "uint32_t", "uint64_t"
    ]

sanitizeHsParam :: Int -> String -> String
sanitizeHsParam idx raw =
  let lowered = case raw of
                  (c : cs) -> toLower c : cs
                  []       -> "arg" ++ show idx
  in if lowered `elem` reservedHsNames
       then lowered ++ "_"
       else lowered
  where
    reservedHsNames =
      [ "case", "class", "data", "default", "deriving", "do", "else"
      , "foreign", "if", "import", "in", "infix", "infixl", "infixr"
      , "instance", "let", "module", "newtype", "of", "then", "type"
      , "where", "real", "stateVar"
      ]

unsnoc :: [a] -> Maybe ([a], a)
unsnoc []       = Nothing
unsnoc [x]      = Just ([], x)
unsnoc (x : xs) = fmap (\(ys, y) -> (x : ys, y)) (unsnoc xs)

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
