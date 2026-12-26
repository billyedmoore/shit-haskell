{-# LANGUAGE ConstraintKinds #-}
module Main where
bad :: Eq Int -> Int
bad _ = 1
main :: IO ()
main = pure ()
