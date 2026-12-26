{-# LANGUAGE FlexibleInstances #-}
module Main where

class Tag a where
  tag :: a -> String

instance Tag a where
  tag _ = "general"

instance Tag Int where
  tag _ = "int"

main :: IO ()
main = putStrLn (tag (1 :: Int))
