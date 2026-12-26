{-# LANGUAGE UnicodeSyntax, ExplicitForAll #-}
module Main where

(⊕) ∷ Int → Int → Int
a ⊕ b = a * 3 + b
infixl 6 ⊕

applyId ∷ ∀ α. (α → α) → α → α
applyId φ χ = φ χ

data Δ α = Δ α deriving Show

main ∷ IO ()
main = do
  let λx = 4 ⊕ 5
  print (applyId (+ 1) λx)
  print (Δ λx)
