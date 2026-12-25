{-# LANGUAGE GADTs, RankNTypes, ScopedTypeVariables, TypeOperators #-}
module Main where

import Data.Type.Equality ((:~:) (..))

data TyRep a where
  TInt  :: TyRep Int
  TBool :: TyRep Bool
  TPair :: TyRep a -> TyRep b -> TyRep (a, b)

eqTy :: TyRep a -> TyRep b -> Maybe (a :~: b)
eqTy TInt TInt = Just Refl
eqTy TBool TBool = Just Refl
eqTy (TPair a1 b1) (TPair a2 b2) = do
  Refl <- eqTy a1 a2
  Refl <- eqTy b1 b2
  Just Refl
eqTy _ _ = Nothing

data Term a where
  LitI  :: Int -> Term Int
  LitB  :: Bool -> Term Bool
  AddI  :: Term Int -> Term Int -> Term Int
  EqI   :: Term Int -> Term Int -> Term Bool
  IfT   :: Term Bool -> Term a -> Term a -> Term a
  PairT :: Term a -> Term b -> Term (a, b)
  FstT  :: Term (a, b) -> Term a
  SndT  :: Term (a, b) -> Term b

eval :: Term a -> a
eval (LitI n)    = n
eval (LitB b)    = b
eval (AddI a b)  = eval a + eval b
eval (EqI a b)   = eval a == eval b
eval (IfT c t e) = if eval c then eval t else eval e
eval (PairT a b) = (eval a, eval b)
eval (FstT p)    = fst (eval p)
eval (SndT p)    = snd (eval p)

newtype CList a = CList { runCList :: forall r. (a -> r -> r) -> r -> r }

fromList :: [a] -> CList a
fromList xs = CList (\c n -> foldr c n xs)

toList :: CList a -> [a]
toList xs = runCList xs (:) []

cMap :: (a -> b) -> CList a -> CList b
cMap f xs = CList (\c n -> runCList xs (c . f) n)

cAppend :: CList a -> CList a -> CList a
cAppend xs ys = CList (\c n -> runCList xs c (runCList ys c n))

cFilter :: (a -> Bool) -> CList a -> CList a
cFilter p xs = CList (\c n -> runCList xs (\a acc -> if p a then c a acc else acc) n)

main :: IO ()
main = do
  let expr =
        IfT
          (EqI (AddI (LitI 2) (LitI 3)) (LitI 5))
          (PairT (AddI (LitI 10) (LitI 20)) (LitB True))
          (PairT (LitI 0) (LitB False))
  print (eval expr, eval (FstT expr), eval (SndT expr))

  let checkCast :: TyRep a -> TyRep b -> a -> Maybe b
      checkCast ra rb x = case eqTy ra rb of
        Just Refl -> Just x
        Nothing   -> Nothing
  print (checkCast (TPair TInt TBool) (TPair TInt TBool) (7, True))
  print (checkCast (TPair TInt TBool) (TPair TBool TInt) (7, True))

  let xs = fromList [1 .. 6 :: Int]
      ys = fromList [7 .. 10 :: Int]
      zs = cMap (* 3) (cFilter even (cAppend xs ys))
  print (toList zs)
  print (runCList zs (+) 0)
