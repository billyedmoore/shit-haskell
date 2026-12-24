{-# LANGUAGE DataKinds, GADTs, KindSignatures, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures #-}
module Main where

import Data.Kind (Type)

data Dir = L | R
data Method (d :: Dir) = ML | MR

type SMethod :: forall (d :: Dir). Method d -> Type
data SMethod m where
  SML :: SMethod ('ML :: Method 'L)
  SMR :: SMethod ('MR :: Method 'R)

impossible :: forall (m :: Method 'R). SMethod m -> String
impossible SML = "should not typecheck"
impossible SMR = "ok"

main :: IO ()
main = putStrLn (impossible SMR)
