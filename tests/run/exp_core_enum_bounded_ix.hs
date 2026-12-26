module Main where
import Data.Ix

data Dir = N | E | S | W deriving (Eq, Ord, Enum, Bounded, Ix, Show)

main :: IO ()
main = do
  print ([minBound .. maxBound] :: [Dir])
  print ([W, S .. N])
  print ([10, 7 .. 0 :: Int])
  print (range ((N, 1 :: Int), (E, 3)))
  print (index ((N, 1 :: Int), (E, 3)) (E, 2))
  print (inRange (E, W) N, inRange (E, W) S)
  print (rangeSize ((N, 1 :: Int), (S, 4)))
