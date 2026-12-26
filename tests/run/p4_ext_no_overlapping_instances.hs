{-# LANGUAGE FlexibleInstances, NoOverlappingInstances #-}
module Main where

class Tag a where
  tag :: a -> String

instance {-# OVERLAPPABLE #-} Tag a where
  tag _ = "generic"

instance {-# OVERLAPPING #-} Tag Int where
  tag _ = "int"

main :: IO ()
main = print (tag (1 :: Int), tag 'x')
