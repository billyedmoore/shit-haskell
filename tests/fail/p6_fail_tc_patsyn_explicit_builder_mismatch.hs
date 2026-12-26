{-# LANGUAGE PatternSynonyms #-}
module Main where
pattern Pair0 :: Int -> (Int, Bool)
pattern Pair0 x <- (x, True) where
  Pair0 x = (x, 123 :: Int)
main :: IO ()
main = pure ()
