{-# LANGUAGE FlexibleInstances #-}
module Main where

class Describe a where
  describe :: a -> String

instance {-# OVERLAPPABLE #-} Describe a where
  describe _ = "general"

instance {-# OVERLAPS #-} Describe a => Describe [a] where
  describe xs = "list(" ++ show (length xs) ++ ")"

instance {-# OVERLAPPING #-} Describe String where
  describe s = "string:" ++ s

instance {-# OVERLAPPING #-} Describe Int where
  describe n = "int:" ++ show n

class Weight a where
  weight :: a -> Int

instance {-# OVERLAPPABLE #-} Weight a where
  weight _ = 1

instance Weight Bool where
  weight True  = 10
  weight False = 20

main :: IO ()
main = do
  putStrLn (describe True)
  putStrLn (describe (42 :: Int))
  putStrLn (describe [1, 2, 3 :: Int])
  putStrLn (describe "hello")
  print (weight (7 :: Int), weight True, weight False, weight "x")
