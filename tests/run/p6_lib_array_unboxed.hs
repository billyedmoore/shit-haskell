module Main where
import Data.Array.Unboxed

main :: IO ()
main = do
  let u :: UArray Int Int
      u = array (0, 5) [(i, i * i) | i <- [0..5]]
      d :: UArray Int Double
      d = listArray (1, 4) [0.5, 1.5, 2.5, 3.5]
      b :: UArray Int Bool
      b = listArray (0, 7) [even i | i <- [0..7]]
  print (elems u, u ! 4, elems (u // [(0, 99)]))
  print (elems d, d ! 3)
  print (elems b, b ! 6, b ! 7)
