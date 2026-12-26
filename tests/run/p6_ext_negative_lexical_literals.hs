{-# LANGUAGE NegativeLiterals, LexicalNegation #-}
module Main where
import Data.Int

add1 :: Int -> Int
add1 x = x + 1

main :: IO ()
main = do
  let x = -128 :: Int8
      y = add1 -10
  print (x, y, 5 - 3 :: Int)
