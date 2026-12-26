{-# LANGUAGE RankNTypes, NoDeepSubsumption #-}
module Main where
f :: Int -> (forall a. a -> a)
f _ x = x
g :: forall a. Int -> a -> a
g = f
main :: IO ()
main = print (g 1 (2 :: Int))
