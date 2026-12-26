{-# LANGUAGE GADTs #-}
module Main where
data T a where
  MkT :: Int -> Maybe a
main :: IO ()
main = pure ()
