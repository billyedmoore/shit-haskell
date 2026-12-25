{-# LANGUAGE ScopedTypeVariables #-}
-- Regression test for Agda/Syntax/Common/Pretty.hs:183:
-- guarded pattern binding with a variable signature pattern (`x :: T | g = e`).
module Main where

formatSpan :: Int -> Int -> Int -> Int -> String
formatSpan sl sc el ec = show sl ++ ":" ++ show sc ++ "-" ++ end
  where
    end :: String
      | sl == el  = show ec
      | otherwise = show el ++ ":" ++ show ec

flag :: Bool
flag = length "abc" == 3

topVal :: Int
  | flag      = 42
  | otherwise = 0

main :: IO ()
main = do
  putStrLn (formatSpan 1 2 1 9)
  putStrLn (formatSpan 1 2 3 9)
  let x :: Int
        | topVal > 10 = topVal + 1
        | otherwise   = 0
  print x
