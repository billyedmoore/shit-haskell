{-# LANGUAGE RankNTypes #-}
module Main where

runSTLike :: (forall s. s -> a) -> a
runSTLike f = f undefined

leak = runSTLike (\s -> s)

main :: IO ()
main = pure ()
