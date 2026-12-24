{-# LANGUAGE AllowAmbiguousTypes, DataKinds, GADTs, KindSignatures, PatternGuards, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures, TypeFamilies #-}
module Main where

import Data.Kind (Type)

data Dir = L | R
data Method (d :: Dir) = ML | MR
data EqDir (a :: Dir) (b :: Dir) where
  ReflDir :: EqDir a a

type family OpenF (d :: Dir) :: Dir where
  OpenF 'L = 'L
  OpenF 'R = 'R

type SMethodO :: forall (d :: Dir). Method d -> Type
data SMethodO m where
  IsOpen :: forall (d :: Dir) (m :: Method (OpenF d)). SMethodO m
  SMLO   :: SMethodO ('ML :: Method 'L)

exploit :: forall (d1 :: Dir) (m :: Method (OpenF d1)).
           SMethodO m -> SMethodO m -> EqDir d1 'R -> String
exploit sm1 sm2 eq
  | IsOpen <- sm1, False = "never"
  | ReflDir <- eq, SMLO <- sm2 = "BYPASSED!"

main :: IO ()
main = putStrLn "ok"
