{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
-- Regression test for pinch-core-0.1.0.0 panic at crates/hsc/src/tc/expr.rs:3286:42
-- ("range start index 2 out of range for slice of length 0"):
-- 1. `collect_gadt_refined_metas` must not pre-skolemize unbound scrutinee metas underneath
--    `Pat::Sig` (such as `Just (Refl :: a :~: b)` or `Just (Refl :: Tag a :~: b)`), so the
--    pattern signature can unify the scrutinee metas with the annotated types.
-- 2. `alt_rows_usage` must restore `AltMark` via `alt_abort` on error and safely unskolemize
--    temporary skolems across outer written metas, wanteds, deferred equalities, and coercions.
module Main where

import Data.Type.Equality ((:~:) (..))

data TBool
data TInt
data TText

data TType a where
  TBool :: TType TBool
  TInt :: TType TInt
  TText :: TType TText

class IsTType a where
  ttype :: TType a

instance IsTType TBool where ttype = TBool
instance IsTType TInt where ttype = TInt
instance IsTType TText where ttype = TText

ttypeEqT :: forall a b. (IsTType a, IsTType b) => Maybe (a :~: b)
ttypeEqT = go (ttype :: TType a) (ttype :: TType b)
  where
    go :: TType x -> TType y -> Maybe (x :~: y)
    go TBool TBool = Just Refl
    go TInt TInt = Just Refl
    go TText TText = Just Refl
    go _ _ = Nothing

data Value a where
  VBool :: Bool -> Value TBool
  VInt :: Int -> Value TInt
  VText :: String -> Value TText

instance Eq (Value a) where
  VBool a == VBool b = a == b
  VInt a == VInt b = a == b
  VText a == VText b = a == b

-- Exact pinch-core `areEqual1` pattern: `ttypeEqT` emits 2 wanteds (`IsTType m1`, `IsTType m2`),
-- and `Just (Refl :: a :~: b)` has an explicit pattern signature over GADT `Refl`.
areEqual1 :: forall a b f. (IsTType a, IsTType b, Eq (f (Value a))) => f (Value a) -> f (Value b) -> Bool
areEqual1 l r = case ttypeEqT of
  Just (Refl :: a :~: b) -> l == r
  Nothing -> False

-- Nested pinch-core `areEqual2` pattern.
areEqual2
  :: forall k1 v1 k2 v2
   . (IsTType k1, IsTType v1, IsTType k2, IsTType v2)
  => [(Value k1, Value v1)]
  -> [(Value k2, Value v2)]
  -> Bool
areEqual2 l r = case ttypeEqT of
  Just (Refl :: k1 :~: k2) -> case ttypeEqT of
    Just (Refl :: v1 :~: v2) -> l == r
    Nothing -> False
  Nothing -> False

-- Exact pinch-core `checkedUnpinch` pattern with a type family inside `Pat::Sig`.
class IsTType (Tag a) => Pinchable a where
  type Tag a
  unpinch :: Value (Tag a) -> Either String a

instance Pinchable Bool where
  type Tag Bool = TBool
  unpinch (VBool b) = Right b

instance Pinchable Int where
  type Tag Int = TInt
  unpinch (VInt n) = Right n

checkedUnpinch :: forall a b. (Pinchable a, IsTType b) => Value b -> Either String a
checkedUnpinch = case ttypeEqT of
  Nothing -> const (Left "type mismatch")
  Just (Refl :: Tag a :~: b) -> unpinch

-- Also exercise temp_skols on a mixed GADT/non-GADT case without Pat::Sig alongside outer wanteds.
data G a where
  GInt :: Int -> G Int
  GStr :: String -> G String

describeG :: (Show a) => a -> G b -> String
describeG x g = case g of
  GInt n -> show x ++ ":" ++ show n
  _ -> show x ++ ":other"

main :: IO ()
main = do
  print (areEqual1 [VInt 1, VInt 2] [VInt 1, VInt 2])
  print (areEqual1 [VInt 1] [VBool True])
  print (areEqual2 [(VInt 1, VText "a")] [(VInt 1, VText "a")])
  print (areEqual2 [(VInt 1, VText "a")] [(VInt 1, VBool False)])
  print (checkedUnpinch (VInt 42) :: Either String Int)
  print (checkedUnpinch (VBool True) :: Either String Int)
  print (checkedUnpinch (VBool True) :: Either String Bool)
  putStrLn (describeG (99 :: Int) (GInt 7))
  putStrLn (describeG (99 :: Int) (GStr "hi"))
