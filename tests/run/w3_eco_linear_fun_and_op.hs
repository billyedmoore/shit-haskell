{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
module Main where

import GHC.Exts (FUN, Multiplicity(..))

-- FUN 'One / 'Many alongside user infix type operator (%) with spaces.
type a % b = (a, b)

data Wrap a = Wrap a deriving Show

fOne ∷ FUN 'One Int (Wrap Int)
fOne x = Wrap x

fMany ∷ FUN 'Many Int Int
fMany x = x + 2

mkTriple ∷ Int ⊸ Bool % String ⊸ (Int, Bool, String)
mkTriple n (b, s) = (n, b, s)

main ∷ IO ()
main = do
  print (fOne 10)
  print (fMany 10)
  print (mkTriple 3 (True, "hi"))
