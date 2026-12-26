{-# LANGUAGE UnicodeSyntax, RankNTypes, GADTs, ScopedTypeVariables #-}
module Main where

import Data.Kind (Type)

data Expr ∷ Type → Type where
  ELit ∷ Int → Expr Int
  EAdd ∷ Expr Int → Expr Int → Expr Int
  EEq  ∷ Eq a ⇒ Expr a → Expr a → Expr Bool
  EIf  ∷ Expr Bool → Expr a → Expr a → Expr a

eval ∷ Expr a → a
eval = \e → case e of
  ELit n     → n
  EAdd x y   → eval x + eval y
  EEq x y    → eval x == eval y
  EIf c t f  → if eval c then eval t else eval f

applyPoly ∷ (∀ a. Show a ⇒ a → String) → (Int, Bool) → (String, String)
applyPoly f (n, b) = (f n, f b)

compute ∷ Maybe Int
compute = do
  x ← Just 10
  y ← Just 32
  pure (x + y)

main ∷ IO ()
main = do
  let e = EIf (EEq (EAdd (ELit 2) (ELit 3)) (ELit 5)) (ELit 100) (ELit 0)
  print (eval e)
  print (applyPoly show (42, True))
  print compute
