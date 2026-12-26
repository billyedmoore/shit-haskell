module Main where

import Data.Word (Word)

-- Literal case matching across Char, Int, Word, Integer, String with gaps & defaults
caseChar :: Char -> Int
caseChar c = case c of
  'a' -> 1
  'z' -> 26
  '\n' -> 100
  '\x03BB' -> 999
  _ -> 0

caseInt :: Int -> String
caseInt n = case n of
  (-100) -> "neg100"
  0 -> "zero"
  1 -> "one"
  1000 -> "k"
  _ -> "other:" ++ show n

caseWord :: Word -> Int
caseWord w = case w of
  0 -> 10
  7 -> 70
  1024 -> 99
  _ -> 1

caseInteger :: Integer -> String
caseInteger x = case x of
  0 -> "z"
  100000000000000000000 -> "big"
  (-100000000000000000000) -> "negbig"
  _ -> "other"

caseStr :: String -> Int
caseStr s = case s of
  "" -> 0
  "alpha" -> 1
  "beta" -> 2
  "gamma" -> 3
  _ -> -1

-- Deep nested case-of-case / join points
joinDispatch :: Int -> Int -> Int
joinDispatch x y =
  let r = case x `mod` 3 of
            0 -> case y `mod` 2 of { 0 -> x + y; _ -> x - y }
            1 -> case y `mod` 2 of { 0 -> x * y; _ -> x + y + 1 }
            _ -> y * 2
  in r * 3 + 1

main :: IO ()
main = do
  print (map caseChar ['a', 'b', 'z', '\n', '\x03BB'])
  print (map caseInt [-100, -1, 0, 1, 50, 1000])
  print (map caseWord [0, 3, 7, 1024, 9999])
  print (map caseInteger [0, 1, 100000000000000000000, -100000000000000000000])
  print (map caseStr ["", "alpha", "beta", "gamma", "delta"])
  print [joinDispatch x y | x <- [0..5], y <- [0..3]]
