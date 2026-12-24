{-# LANGUAGE TypeData #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE GADTs #-}
module Main where

import Data.Kind (Type)

type data Mode = Fast | Slow

type data Tagged a = MkTagged a

type family ModeCost (m :: Mode) :: Type where
  ModeCost Fast = Int
  ModeCost Slow = String

data Proxy (a :: k) = Proxy

data Box (m :: Mode) where
  FastBox :: ModeCost Fast -> Box Fast
  SlowBox :: ModeCost Slow -> Box Slow

showBox :: Box m -> String
showBox (FastBox n) = "fast:" ++ show n
showBox (SlowBox s) = "slow:" ++ s

useTagged :: Proxy (MkTagged Int) -> String
useTagged Proxy = "tagged"

main :: IO ()
main = do
  putStrLn (showBox (FastBox 42))
  putStrLn (showBox (SlowBox "steady"))
  putStrLn (useTagged Proxy)
