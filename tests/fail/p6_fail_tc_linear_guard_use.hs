{-# LANGUAGE LinearTypes #-}
module Main where
consume :: Int %1 -> Bool
consume 0 = True
consume _ = False
bad :: Int %1 -> Int
bad x
  | consume x = x
  | otherwise = x
main :: IO ()
main = print (bad 1)
