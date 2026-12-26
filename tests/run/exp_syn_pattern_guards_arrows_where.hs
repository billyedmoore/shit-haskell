{-# LANGUAGE PatternGuards #-}
module Main where

lookupSum :: [(String, Int)] -> String -> String -> Int
lookupSum env k1 k2
  | Just a <- lookup k1 env
  , Just b <- lookup k2 env
  , let tot = a + b
  , tot > 10 = tot * 2
  | Just a <- lookup k1 env = a
  | otherwise = -1

main :: IO ()
main = do
  let e = [("a", 7), ("b", 8), ("c", 1)]
  print [lookupSum e "a" "b", lookupSum e "a" "c", lookupSum e "a" "z", lookupSum e "z" "b"]
