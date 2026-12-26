{-# LANGUAGE Haskell2010, NoRank2Types #-}
module Main where
f :: (forall a. a -> a) -> Int
f g = g 1
main :: IO ()
main = print (f id)
