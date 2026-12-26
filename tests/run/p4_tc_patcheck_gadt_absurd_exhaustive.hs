{-# LANGUAGE GADTs, EmptyCase #-}
module Main where

import Data.Void (Void, absurd)

data G a where
  GInt  :: Int -> G Int
  GBool :: Bool -> G Bool

evalInt :: G Int -> Int
evalInt (GInt n) = n

data StrictOr = Ok Int | Dead !Void

extract :: StrictOr -> Int
extract (Ok n) = n

emptyVoid :: Void -> Int
emptyVoid v = case v of {}

main :: IO ()
main = do
  print (evalInt (GInt 42))
  print (extract (Ok 7))
  let _ = emptyVoid
  let _ = absurd
  pure ()
