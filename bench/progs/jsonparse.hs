-- Recursive-descent JSON parser, AST rewrite, and canonical serializer: sum-type dispatch,
-- Either error threading, character scanning, and tree allocation.
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Data.Bits (xor)
import Data.Char (isDigit, ord)
import Data.Word (Word64)

data JVal
  = JNull
  | JBool !Bool
  | JInt !Int
  | JStr String
  | JArr [JVal]
  | JObj [(String, JVal)]

type Parser a = String -> Either String (a, String)

skipWS :: String -> String
skipWS (' ' : cs) = skipWS cs
skipWS ('\n' : cs) = skipWS cs
skipWS ('\t' : cs) = skipWS cs
skipWS ('\r' : cs) = skipWS cs
skipWS cs = cs

parseVal :: Parser JVal
parseVal s = case skipWS s of
  ('{' : cs) -> parseObj (skipWS cs) []
  ('[' : cs) -> parseArr (skipWS cs) []
  ('"' : cs) -> case parseStr cs [] of
    Left e -> Left e
    Right (str, rest) -> Right (JStr str, rest)
  ('t' : 'r' : 'u' : 'e' : cs) -> Right (JBool True, cs)
  ('f' : 'a' : 'l' : 's' : 'e' : cs) -> Right (JBool False, cs)
  ('n' : 'u' : 'l' : 'l' : cs) -> Right (JNull, cs)
  cs -> parseInt cs

parseStr :: String -> String -> Either String (String, String)
parseStr [] _ = Left "unterminated string"
parseStr ('"' : cs) acc = Right (reverse acc, cs)
parseStr ('\\' : c : cs) acc = parseStr cs (c : acc)
parseStr (c : cs) acc = parseStr cs (c : acc)

parseInt :: Parser JVal
parseInt ('-' : cs) = case parseDigits cs 0 0 of
  (0, _, _) -> Left "expected digit after minus"
  (_, n, rest) -> Right (JInt (negate n), rest)
parseInt cs = case parseDigits cs 0 0 of
  (0, _, _) -> Left "expected value"
  (_, n, rest) -> Right (JInt n, rest)

parseDigits :: String -> Int -> Int -> (Int, Int, String)
parseDigits (c : cs) !cnt !acc
  | isDigit c = parseDigits cs (cnt + 1) (acc * 10 + (ord c - ord '0'))
parseDigits cs !cnt !acc = (cnt, acc, cs)

parseArr :: String -> [JVal] -> Either String (JVal, String)
parseArr (']' : cs) acc = Right (JArr (reverse acc), cs)
parseArr cs acc = case parseVal cs of
  Left e -> Left e
  Right (v, rest) -> case skipWS rest of
    (',' : r2) -> parseArr (skipWS r2) (v : acc)
    (']' : r2) -> Right (JArr (reverse (v : acc)), r2)
    _ -> Left "expected ',' or ']'"

parseObj :: String -> [(String, JVal)] -> Either String (JVal, String)
parseObj ('}' : cs) acc = Right (JObj (reverse acc), cs)
parseObj ('"' : cs) acc = case parseStr cs [] of
  Left e -> Left e
  Right (k, r1) -> case skipWS r1 of
    (':' : r2) -> case parseVal r2 of
      Left e -> Left e
      Right (v, r3) -> case skipWS r3 of
        (',' : r4) -> parseObj (skipWS r4) ((k, v) : acc)
        ('}' : r4) -> Right (JObj (reverse ((k, v) : acc)), r4)
        _ -> Left "expected ',' or '}'"
    _ -> Left "expected ':'"
parseObj _ _ = Left "expected object key"

transform :: JVal -> JVal
transform (JInt n) = JInt (n * 3 + 1)
transform (JBool b) = JBool (not b)
transform (JArr xs) = JArr (map transform xs)
transform (JObj kvs) = JObj [(k, transform v) | (k, v) <- kvs]
transform v = v

showVal :: JVal -> ShowS
showVal JNull = showString "null"
showVal (JBool True) = showString "true"
showVal (JBool False) = showString "false"
showVal (JInt n) = shows n
showVal (JStr s) = showChar '"' . showString s . showChar '"'
showVal (JArr xs) = showChar '[' . sepBy (showChar ',') (map showVal xs) . showChar ']'
showVal (JObj kvs) = showChar '{' . sepBy (showChar ',') (map showKV kvs) . showChar '}'
  where
    showKV (k, v) = showChar '"' . showString k . showString "\":" . showVal v

sepBy :: ShowS -> [ShowS] -> ShowS
sepBy _ [] = id
sepBy _ [x] = x
sepBy s (x : xs) = x . s . sepBy s xs

fnv64 :: Word64 -> String -> Word64
fnv64 !h [] = h
fnv64 !h (c : cs) = fnv64 ((h `xor` fromIntegral (ord c)) * 1099511628211) cs

mkRecord :: Int -> String
mkRecord i =
  "{\"id\":" ++ show i
  ++ ",\"name\":\"item_" ++ show (i `mod` 97)
  ++ "\",\"active\":" ++ (if even i then "true" else "false")
  ++ ",\"scores\":[" ++ show (i * 7 `mod` 1000) ++ "," ++ show (i * 13 `mod` 1000) ++ "," ++ show (negate (i `mod` 50)) ++ "]"
  ++ ",\"meta\":{\"tag\":\"t" ++ show (i `mod` 17) ++ "\",\"nil\":null}}"

mkDoc :: Int -> String
mkDoc n = "[" ++ go 0 ++ "]"
  where
    go i
      | i >= n - 1 = mkRecord i
      | otherwise = mkRecord i ++ "," ++ go (i + 1)

main :: IO ()
main = do
  let doc = mkDoc 600
      go :: Int -> Word64 -> Word64
      go 0 !acc = acc
      go !k !acc = case parseVal doc of
        Left err -> error err
        Right (v, rest) -> case skipWS rest of
          "" ->
            let out = showVal (transform v) ""
                !h = fnv64 acc out
            in go (k - 1) h
          _ -> error "trailing input"
  print (go 36 14695981039346656037)
