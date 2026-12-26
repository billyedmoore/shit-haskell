{-# LANGUAGE TypeFamilyDependencies #-}
module Main where

-- Illegal: violates injectivity r -> a because both Int and Char map to Bool.
type family BadInj a = r | r -> a where
  BadInj Int  = Bool
  BadInj Char = Bool

main :: IO ()
main = pure ()
