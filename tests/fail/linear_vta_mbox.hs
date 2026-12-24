{-# LANGUAGE LinearTypes, GADTs, DataKinds, TypeApplications #-}
module Main where

import GHC.Types (Multiplicity(..))

data MBox m a where
  MBox :: a %m -> MBox m a

t :: a -> MBox 'One a
t = MBox @_ @'One

main :: IO ()
main = case t (1 :: Int) of
  MBox n -> print n
