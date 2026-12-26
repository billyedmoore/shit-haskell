module Main where
import qualified Data.Array as A
import Data.Array.ST
import Data.Array.Unboxed

main :: IO ()
main = do
  let hist = A.accumArray (+) (0 :: Int) (0, 4) [(1, 10), (3, 5), (1, 7), (4, 2)]
  print (A.assocs hist)

  let u :: UArray (Int, Int) Int
      u = runSTUArray $ do
        arr <- newArray ((0, 0), (2, 2)) 0
        mapM_ (\i -> writeArray arr (i, i) (i + 1)) [0..2]
        writeArray arr (0, 2) 99
        pure arr
  print (assocs u)
