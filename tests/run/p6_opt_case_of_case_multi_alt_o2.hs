module Main where

data Tag = T1 Int | T2 Int Int | T3 Bool | T4 | T5 Char deriving Show

classify :: Int -> Tag
classify n
  | n < 0     = T1 (negate n)
  | n == 0    = T4
  | even n    = T2 n (n `div` 2)
  | n `mod` 3 == 0 = T3 True
  | otherwise = T5 (toEnum (65 + (n `mod` 26)))

score :: Int -> Int
score n = case (case classify n of
                  T1 a   -> if a > 5 then Left a else Right (a * 2)
                  T2 a b -> Left (a + b)
                  T3 b   -> if b then Right 100 else Right 0
                  T4     -> Right (-1)
                  T5 c   -> Left (fromEnum c)) of
            Left x  -> x * 3 + 1
            Right y -> y * 5 - 2

main :: IO ()
main = print [score i | i <- [-10..15]]
