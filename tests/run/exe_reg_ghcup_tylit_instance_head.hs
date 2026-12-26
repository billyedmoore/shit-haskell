{-# LANGUAGE DataKinds, MultiParamTypeClasses, PolyKinds #-}
module Main where

import Data.Proxy (Proxy(..))

-- Regression for ghcup (GHCup.Types.Optics): GHC allows type-level literals
-- (Symbol, Natural, Char) as nullary type constructors in instance heads
-- without FlexibleInstances.
class Label (s :: k) a where
  labelVal :: Proxy s -> a -> String

instance Label "dirs" Int where
  labelVal _ n = "dirs:" ++ show n

instance Label 42 Bool where
  labelVal _ b = "42:" ++ show b

main :: IO ()
main = do
  putStrLn (labelVal (Proxy :: Proxy "dirs") (7 :: Int))
  putStrLn (labelVal (Proxy :: Proxy 42) True)
