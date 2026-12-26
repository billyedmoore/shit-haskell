{-# LANGUAGE TemplateHaskell #-}
module Main (main) where

import P5THLib (spower, spowerDo)

pow5 :: Int -> Int
pow5 n = $$(spower 5 [|| n ||])

pow4Plus1 :: Int -> Int
pow4Plus1 n = $$(spowerDo 4 [|| n ||])

main :: IO ()
main = do
  print (map pow5 [0, 1, 2, 3])
  print (map pow4Plus1 [0, 1, 2, 3])
