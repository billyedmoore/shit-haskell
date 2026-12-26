{-# LANGUAGE RankNTypes, NoImpredicativeTypes #-}
module Main where

bad :: [forall a. a -> a]
bad = [id]

main :: IO ()
main = pure ()
