{-# LANGUAGE DataKinds, PolyKinds, StandaloneKindSignatures, TypeOperators, GADTs, ConstraintKinds, TypeFamilies, ScopedTypeVariables, TypeApplications #-}
module Main where

import Data.Kind (Type, Constraint)

type Dict :: Constraint -> Type
data Dict c where
  Dict :: c => Dict c

type All :: (k -> Constraint) -> [k] -> Constraint
type family All c xs where
  All c '[] = ()
  All c (x ': xs) = (c x, All c xs)

type HList :: [Type] -> Type
data HList xs where
  HNil  :: HList '[]
  (:::) :: x -> HList xs -> HList (x ': xs)
infixr 5 :::

showHList :: All Show xs => HList xs -> [String]
showHList HNil = []
showHList (x ::: xs) = show x : showHList xs

type P :: forall {k}. k -> Type
data P a = P

withDict :: Dict c -> (c => r) -> r
withDict Dict r = r

main :: IO ()
main = do
  let hl = (42 :: Int) ::: True ::: "hello" ::: 'z' ::: HNil
  print (showHList hl)
  let d = Dict @(Show Int)
  print (withDict d (show (123 :: Int)))
  let _ = (P @'True, P @Int, P @Maybe)
  print (length (showHList hl))
