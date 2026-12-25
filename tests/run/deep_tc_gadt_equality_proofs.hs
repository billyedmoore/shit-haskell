{-# LANGUAGE GADTs, TypeOperators, ScopedTypeVariables #-}
module Main where

import Data.Type.Equality ((:~:) (..), gcastWith, sym, trans)

data SType a where
  SInt  :: SType Int
  SBool :: SType Bool
  SStr  :: SType String
  SList :: SType a -> SType [a]
  SPair :: SType a -> SType b -> SType (a, b)

decEqType :: SType a -> SType b -> Maybe (a :~: b)
decEqType SInt  SInt  = Just Refl
decEqType SBool SBool = Just Refl
decEqType SStr  SStr  = Just Refl
decEqType (SList a) (SList b) = do
  Refl <- decEqType a b
  pure Refl
decEqType (SPair a1 a2) (SPair b1 b2) = do
  Refl <- decEqType a1 b1
  Refl <- decEqType a2 b2
  pure Refl
decEqType _ _ = Nothing

data Dyn where
  Dyn :: SType a -> a -> Dyn

fromDyn :: SType b -> Dyn -> Maybe b
fromDyn target (Dyn src val) = do
  eq <- decEqType src target
  pure (gcastWith eq val)

composeProof :: (a :~: b) -> (c :~: b) -> a -> c
composeProof p1 p2 x = gcastWith (trans p1 (sym p2)) x

main :: IO ()
main = do
  let d1 = Dyn (SList SInt) [1, 2, 3]
      d2 = Dyn (SPair SStr SBool) ("ok", True)
  print (fromDyn (SList SInt) d1)
  print (fromDyn (SList SBool) d1)
  print (fromDyn (SPair SStr SBool) d2)
  print (fromDyn (SPair SStr SInt) d2)
  let eq1 = case decEqType (SPair SInt SStr) (SPair SInt SStr) of
              Just p  -> p
              Nothing -> error "impossible"
  print (composeProof eq1 eq1 (42, "proof"))
