{-# LANGUAGE RelaxedLayout #-}
module Main where
f :: Int -> Int
f x = let y = x + 1
  z = y + 1
  in z
main :: IO ()
main = print (f 1)
