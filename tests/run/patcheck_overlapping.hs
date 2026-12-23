module Main where

data Color = Red | Green | Blue

overlapFun :: Color -> Int
overlapFun Red = 1
overlapFun _ = 2
overlapFun Blue = 3

overlapCase :: Either Int Bool -> Int
overlapCase e = case e of
  Left n -> n
  Right True -> 1
  Right False -> 0
  _ -> 99

overlapLit :: Int -> Int
overlapLit 0 = 10
overlapLit 0 = 20
overlapLit n = n

main :: IO ()
main = print (overlapFun Red, overlapCase (Right False), overlapLit 0)
