{-# LANGUAGE TypeFamilies, DataKinds, GADTs, ScopedTypeVariables #-}
module Main where

type family IsInt a :: Bool where
  IsInt Int = 'True
  IsInt a   = 'False

data SBool (b :: Bool) where
  STrue  :: SBool 'True
  SFalse :: SBool 'False

-- `a` is not apart from `Int`, so `IsInt a` must NOT reduce to `'False`
bad :: forall a. SBool (IsInt a)
bad = SFalse

main :: IO ()
main = pure ()
