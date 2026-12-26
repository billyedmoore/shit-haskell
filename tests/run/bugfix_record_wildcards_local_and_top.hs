{-# LANGUAGE RecordWildCards #-}
module Main where

data Point = Point { px :: Int, py :: Int, pz :: Int } deriving Show

mkPoint :: Int -> Int -> Int -> Point
mkPoint px py pz = Point {..}

shiftPoint :: Point -> Point
shiftPoint Point {..} =
  let px' = px + 1
      py' = py + 2
  in Point { px = px', py = py', .. }

main :: IO ()
main = do
  let p = mkPoint 3 4 100
  print p
  print (shiftPoint p)
