{-# LANGUAGE LexicalNegation, NegativeLiterals #-}
module Main where
import Data.Int (Int8)

add2 :: Int -> Int -> Int
add2 x y = x + y

main :: IO ()
main = do
  let min8 = -128 :: Int8
      r1 = add2 -5 -7
      r2 = 10 - 3
      r3 = negate -4 :: Int
      r4 = map (- 2) [10, 20, 30 :: Int]
  print (min8, r1, r2, r3, r4)
