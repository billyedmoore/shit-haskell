{-# LANGUAGE PatternSynonyms #-}
module Main where
pattern BadPair :: Int -> (Int, Int)
pattern BadPair x <- (x, _)
  where
    BadPair x = (x, "not-an-int")
main :: IO ()
main = pure ()
