module Main where

import Data.Ix

data Color = Red | Green | Blue | Yellow
  deriving (Eq, Ord, Show, Ix)

data Coord = Coord Int Color
  deriving (Eq, Ord, Show, Ix)

data Triple a b c = Triple a b c
  deriving (Eq, Ord, Show, Ix)

data Unit = Unit
  deriving (Eq, Ord, Show, Ix)

newtype Tag = Tag Int
  deriving (Eq, Ord, Show, Ix)

main :: IO ()
main = do
  print (range (Green, Yellow))
  print (map (index (Green, Yellow)) (range (Green, Yellow)))
  print (inRange (Green, Blue) Red, inRange (Green, Blue) Green, inRange (Green, Blue) Yellow)
  print (rangeSize (Green, Yellow), rangeSize (Yellow, Green))

  let cb = (Coord 1 Green, Coord 2 Blue)
  print (range cb)
  print (map (index cb) (range cb))
  print (inRange cb (Coord 1 Red), inRange cb (Coord 2 Green), inRange cb (Coord 3 Green))
  print (rangeSize cb, rangeSize (Coord 2 Blue, Coord 1 Green))

  let tb = (Triple 0 False Red, Triple 1 True Green)
  print (range tb)
  print (map (index tb) (range tb))
  print (rangeSize tb)

  print (range (Unit, Unit), index (Unit, Unit) Unit, inRange (Unit, Unit) Unit, rangeSize (Unit, Unit))
  print (range (Tag 2, Tag 5), index (Tag 2, Tag 5) (Tag 4), inRange (Tag 2, Tag 5) (Tag 1))
