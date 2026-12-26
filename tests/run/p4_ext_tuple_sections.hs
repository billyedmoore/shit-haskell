{-# LANGUAGE TupleSections #-}
module Main where

main :: IO ()
main = do
  let f = (, "mid", )
      g = (1 :: Int, )
  print (f True (9 :: Int), g 'a')
