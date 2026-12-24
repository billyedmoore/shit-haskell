{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE RankNTypes #-}
module Main where

badDupPoly :: forall m a. a %m -> (a, a)
badDupPoly x = (x, x)

main :: IO ()
main = print (badDupPoly (1 :: Int))
