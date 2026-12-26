module Main where
import Data.Array

main :: IO ()
main = do
  let a = array (1 :: Int, 5) [(i, i * 10) | i <- [1..5]]
      b = listArray ((0 :: Int, 0 :: Int), (1, 2)) ['a'..'f']
      c = a // [(2, 99), (5, 500)]
  print (bounds a, indices a, elems a, assocs a)
  print (a ! 3, c ! 2, c ! 5)
  print (b ! (1, 1), elems (fmap succ b))
