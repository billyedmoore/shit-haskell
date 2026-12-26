{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies, FlexibleInstances #-}
module Main where

class Step1 a b | a -> b where
  step1 :: a -> b

class Step2 b c | b -> c where
  step2 :: b -> c

instance Step1 Int String where
  step1 n = show (n + 1)

instance Step2 String [Char] where
  step2 s = reverse s

pipeline :: (Step1 a b, Step2 b c) => a -> c
pipeline = step2 . step1

main :: IO ()
main = putStrLn (pipeline (123 :: Int))
