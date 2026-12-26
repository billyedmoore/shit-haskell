{-# LANGUAGE FlexibleInstances, MultiParamTypeClasses #-}
module Main where

class Classify a where
  classify :: a -> String

instance {-# OVERLAPPABLE #-} Classify a where
  classify _ = "any"

instance {-# OVERLAPPABLE #-} Classify a => Classify [a] where
  classify xs = "list-of-" ++ case xs of { (x:_) -> classify x; [] -> "empty" }

instance {-# OVERLAPPING #-} Classify String where
  classify s = "string:" ++ s

instance {-# OVERLAPPING #-} Classify Int where
  classify n = "int:" ++ show n

instance {-# OVERLAPS #-} Classify (Int, Int) where
  classify (a, b) = "int-pair:" ++ show (a + b)

-- Incoherent instance choice inside polymorphic context
class Pick a where
  pick :: a -> String

instance {-# INCOHERENT #-} Pick a where
  pick _ = "poly-default"

instance {-# OVERLAPPING #-} Pick Bool where
  pick b = "bool:" ++ show b

usePoly :: a -> String
usePoly = pick

main :: IO ()
main = do
  putStrLn (classify True)
  putStrLn (classify (42 :: Int))
  putStrLn (classify "hello")
  putStrLn (classify ([1, 2 :: Int]))
  putStrLn (classify (3 :: Int, 4 :: Int))
  putStrLn (classify (3 :: Int, True))
  putStrLn (pick True)
  putStrLn (usePoly True)
  putStrLn (usePoly (1 :: Int))
