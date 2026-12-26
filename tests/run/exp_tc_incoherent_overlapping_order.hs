{-# LANGUAGE FlexibleInstances, MultiParamTypeClasses #-}
module Main where

class Tag a where
  tagOf :: a -> String

instance {-# OVERLAPPABLE #-} Tag a where
  tagOf _ = "generic"

instance {-# OVERLAPPING #-} Tag Int where
  tagOf _ = "int"

instance {-# OVERLAPS #-} Tag [Char] where
  tagOf _ = "string"

class Pick a b where
  pick :: a -> b -> String

instance {-# INCOHERENT #-} Pick a b where
  pick _ _ = "incoh-general"

instance {-# OVERLAPPING #-} Pick Int Int where
  pick _ _ = "int-int"

polyPick :: a -> b -> String
polyPick = pick

main :: IO ()
main = do
  putStrLn (tagOf (1 :: Int))
  putStrLn (tagOf "abc")
  putStrLn (tagOf True)
  putStrLn (pick (1 :: Int) (2 :: Int))
  putStrLn (polyPick (1 :: Int) (2 :: Int))
