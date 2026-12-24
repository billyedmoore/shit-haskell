{-# LANGUAGE DataKinds, GADTs, KindSignatures, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures, TypeFamilies #-}
module Main where

import Data.Kind (Type)

data Dir = L | R
data Method (d :: Dir) = ML | MR
data EqDir (a :: Dir) (b :: Dir) where
  ReflDir :: EqDir a a

type SMethod :: forall (d :: Dir). Method d -> Type
data SMethod m where
  SML :: SMethod ('ML :: Method 'L)
  SMR :: SMethod ('MR :: Method 'R)

type family F (d :: Dir) :: Type where
  F 'L = Int
  F 'R = Bool

forgeLR :: forall (d :: Dir) (m :: Method d). SMethod m -> EqDir 'L 'R
forgeLR sm =
  let eqL = (case sm of SML -> ReflDir) :: EqDir 'L d
  in eqL

castWith :: EqDir a b -> F a -> F b
castWith ReflDir x = x

main :: IO ()
main = print (castWith (forgeLR SML) 42)
