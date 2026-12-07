{-# LANGUAGE TypeFamilies, FlexibleContexts, ScopedTypeVariables, TypeApplications, AllowAmbiguousTypes #-}
module Main where

-- Minimized from crypton-2.3.2 Crypto/PubKey/MLKEM.hs:374:
-- Superclass type-family equality (DecapsulationKey p ~ MLKEMDecapsulationKey p)
-- must interact with deferred equalities to resolve `p`.

data MLKEM512 = MLKEM512
newtype MLKEMDecapsulationKey p = MLKEMDecapKey Int

class KEM p where
  type DecapsulationKey p
  decaps :: DecapsulationKey p -> Int

instance KEM MLKEM512 where
  type DecapsulationKey MLKEM512 = MLKEMDecapsulationKey MLKEM512
  decaps (MLKEMDecapKey n) = n + 1

class (KEM p, DecapsulationKey p ~ MLKEMDecapsulationKey p) => MLKEM p where
  mlkemParamSize :: Int

instance MLKEM MLKEM512 where
  mlkemParamSize = 512

useMLKEM :: forall p. MLKEM p => DecapsulationKey p -> Int
useMLKEM dk = mlkemParamSize @p + decaps @p dk

main :: IO ()
main = do
  let k :: MLKEMDecapsulationKey MLKEM512
      k = MLKEMDecapKey 10
  print (useMLKEM k)
