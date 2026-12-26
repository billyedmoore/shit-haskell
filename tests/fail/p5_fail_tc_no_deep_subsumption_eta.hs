{-# LANGUAGE GHC2021, RankNTypes, NoDeepSubsumption #-}
module Main where

-- Requires DeepSubsumption to eta-expand under an arrow
bad :: (Int -> (forall a. a -> a)) -> (forall a. Int -> a -> a)
bad f = f

main :: IO ()
main = pure ()
