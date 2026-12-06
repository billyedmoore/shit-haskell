{-# LANGUAGE DeriveGeneric #-}
module Main where

import GHC.Generics

data Local = Local Int deriving (Generic)

main :: IO ()
main = do
  putStrLn (packageName (from True))
  putStrLn (packageName (from (Just (1 :: Int))))
  putStrLn (packageName (from ()))
  putStrLn (packageName (from (Local 1)))
