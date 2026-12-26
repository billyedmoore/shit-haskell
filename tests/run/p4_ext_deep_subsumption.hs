{-# LANGUAGE RankNTypes, DeepSubsumption #-}
module Main where

-- DeepSubsumption allows coercing (Int -> forall a. a -> a) to (forall a. Int -> a -> a)
f :: Int -> (forall a. a -> a)
f _ x = x

g :: forall a. Int -> a -> a
g = f

main :: IO ()
main = print (g 1 (42 :: Int), g 2 "ok")
