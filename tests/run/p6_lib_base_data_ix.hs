module Main where
import Control.Exception (SomeException, evaluate, try)
import Data.Ix

data Dir = N | E | S | W deriving (Eq, Ord, Show, Ix)

main :: IO ()
main = do
  print (range ((1 :: Int, 'a'), (2, 'c')))
  print (index ((1 :: Int, 'a'), (2, 'c')) (2, 'b'))
  print (inRange ((1 :: Int, 'a'), (2, 'c')) (2, 'd'))
  print (rangeSize ((1 :: Int, 'a'), (2, 'c')))
  print (range (E, W), index (E, W) S, rangeSize (W, N))
  r <- try (evaluate (index (1 :: Int, 5) 9)) :: IO (Either SomeException Int)
  print (either (const "OOB") show r)
