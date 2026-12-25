{-# LANGUAGE LexicalNegation #-}
module Main where

main :: IO ()
main = do
  let sec = (- 5) :: Int -> Int
  print (sec 12)
  print (map (- 3) [10, 20, 30 :: Int])
  print (id -5 :: Int)
  let y = 9 :: Int
  print (id -y)
  print (id -(y + 2))
  print (-5 :: Int)
  print (10 - 3 :: Int, 10-3 :: Int, (10 -) (3 :: Int), (-) (10 :: Int) 3)
  print ((- -5) (10 :: Int))
