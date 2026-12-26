{-# LANGUAGE FlexibleInstances, OverlappingInstances #-}
module Main where

class Tag a where
  tag :: a -> String

instance Tag a where
  tag _ = "generic"

instance Tag Int where
  tag _ = "int"

main :: IO ()
main = print (tag (1 :: Int), tag True, tag "hi")
