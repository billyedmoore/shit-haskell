{-# LANGUAGE
    -- line comment inside LANGUAGE pragma
    PolyKinds,
    {- block comment inside LANGUAGE pragma -}
    StandaloneKindSignatures,
    GADTs #-}
module Main where

import Data.Kind (Type)

-- Visible dependent quantification `forall k ->` in kind signature + LANGUAGE pragma comments.
type Tagged :: forall k -> k -> Type
data Tagged k a where
  MkTagged :: Int -> Tagged k a

unTag :: Tagged k a -> Int
unTag (MkTagged n) = n

main :: IO ()
main = print (unTag (MkTagged 123 :: Tagged Type Int))
