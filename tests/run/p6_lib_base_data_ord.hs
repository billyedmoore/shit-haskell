module Main where
import Data.List (sort, sortBy)
import Data.Ord

main :: IO ()
main = do
  print (sort (map Down [3, 1, 4, 1, 5, 9 :: Int]))
  print (sortBy (comparing snd <> comparing (Down . fst)) [(1 :: Int, 'b'), (2, 'a'), (3, 'b'), (0, 'a')])
  print [clamp (10 :: Int, 20) x | x <- [5, 10, 15, 20, 25]]
  print (mconcat [EQ, LT, GT], EQ <> GT, LT <> GT)
