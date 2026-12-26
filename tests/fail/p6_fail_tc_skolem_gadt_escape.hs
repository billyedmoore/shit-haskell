{-# LANGUAGE GADTs #-}
module Main where
data Box where
  Box :: Show a => a -> Box
unwrap (Box x) = x
main :: IO ()
main = pure ()
