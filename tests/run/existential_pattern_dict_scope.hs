{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE GADTs #-}
-- Existential/GADT constructor dictionaries must be in scope for nested literal patterns.
module Main where

data Box where
  Box :: (Eq a, Num a, Show a) => a -> Box

classify :: Box -> String
classify (Box 0) = "zero"
classify (Box 1) = "one"
classify (Box (-2)) = "neg-two"
classify (Box x) = "other:" ++ show x

main :: IO ()
main = do
  putStrLn (classify (Box (0 :: Int)))
  putStrLn (classify (Box (1 :: Int)))
  putStrLn (classify (Box (-2 :: Integer)))
  putStrLn (classify (Box (9 :: Int)))
