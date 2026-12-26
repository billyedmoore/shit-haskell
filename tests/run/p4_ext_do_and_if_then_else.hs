{-# LANGUAGE Haskell98, DoAndIfThenElse #-}
module Main where

choose :: Bool -> IO Int
choose b = do
  if b
  then return 1
  else return 2

main :: IO ()
main = do
  a <- choose True
  b <- choose False
  print (a, b)
