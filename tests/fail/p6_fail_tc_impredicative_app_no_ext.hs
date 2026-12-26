{-# LANGUAGE RankNTypes, NoImpredicativeTypes #-}
module Main where
bad :: Maybe (forall a. a -> a)
bad = Just id
main :: IO ()
main = pure ()
