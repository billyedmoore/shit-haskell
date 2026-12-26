{-# LANGUAGE FlexibleInstances, MultiParamTypeClasses #-}
module Main where

class Tag a where
  tag :: a -> String

instance {-# OVERLAPPABLE #-} Tag a where
  tag _ = "generic"

instance {-# OVERLAPPING #-} Tag Int where
  tag n = "int:" ++ show n

instance {-# OVERLAPS #-} Tag [Char] where
  tag s = "string:" ++ s

class Combine a b where
  combine :: a -> b -> String

instance {-# INCOHERENT #-} Combine a b where
  combine _ _ = "any-any"

instance {-# OVERLAPPING #-} Combine Int Bool where
  combine n b = show n ++ "/" ++ show b

usePoly :: Tag a => a -> String
usePoly = tag

useIncoh :: a -> b -> String
useIncoh = combine

main :: IO ()
main = do
  putStrLn (tag (42 :: Int))
  putStrLn (tag "abc")
  putStrLn (tag True)
  putStrLn (usePoly (42 :: Int))
  putStrLn (combine (7 :: Int) True)
  putStrLn (useIncoh (7 :: Int) True)
