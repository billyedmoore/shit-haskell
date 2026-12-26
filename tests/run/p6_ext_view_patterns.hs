{-# LANGUAGE ViewPatterns #-}
module Main where
import Data.List (stripPrefix)

matchPref :: String -> String -> String
matchPref pref (stripPrefix pref -> Just rest) = "matched:" ++ rest
matchPref _ s = "no:" ++ s

chained :: [Int] -> Int
chained (reverse -> (head -> x)) = x * 10

main :: IO ()
main = do
  putStrLn (matchPref "pre-" "pre-hello")
  putStrLn (matchPref "pre-" "world")
  print (chained [1, 2, 3, 7])
