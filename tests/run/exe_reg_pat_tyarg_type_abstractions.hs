{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE NoTypeApplications #-}
{-# LANGUAGE TypeAbstractions #-}

-- Regression test for sbv-11.0 (cryptol) Data/SBV/Tools/KnuckleDragger.hs:
-- TypeAbstractions allows arbitrary `@t` type arguments in constructor patterns
-- (e.g., `\(Forall @"a" a) -> ...`) even without TypeApplications enabled.

module Main where

import GHC.TypeLits (Symbol)

data Forall (nm :: Symbol) a = Forall a

unwrapA :: Forall "a" Int -> Int
unwrapA = \(Forall @"a" x) -> x + 1

main :: IO ()
main = print (unwrapA (Forall 41))
