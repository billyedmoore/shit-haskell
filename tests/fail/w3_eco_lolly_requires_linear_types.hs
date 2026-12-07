{-# LANGUAGE UnicodeSyntax #-}
module Main where

-- ⊸ under UnicodeSyntax requires LinearTypes (matches GHC 9.12.2).
f ∷ Int ⊸ Int
f x = x

main ∷ IO ()
main = print (f 1)
