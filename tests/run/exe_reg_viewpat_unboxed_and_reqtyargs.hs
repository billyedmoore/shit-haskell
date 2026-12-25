{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}
-- Regression test for:
-- 1. ViewPatterns inside unboxed tuple and unboxed sum patterns (aihc-parser Escape pattern).
-- 2. RequiredTypeArguments term-level visible type arguments (dnsbase withNat16 pattern)
--    coexisting with kind-level visible dependent quantification (`forall k ->`).
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (Typeable, typeRep)
import Data.Word (Word16)
import GHC.Exts (Int (..), Int#, proxy#)
import GHC.TypeNats (type (+), CmpNat, KnownNat, Nat, SNat (..), pattern SNat, natVal', withSomeSNat)
import Unsafe.Coerce (unsafeCoerce)

-- 1. ViewPatterns inside unboxed tuples and unboxed sums (aihc-parser pattern)
boxInt :: Int# -> Int
boxInt n# = I# n#

doubleInt :: Int -> Int
doubleInt x = x * 2

pattern Escape :: Int -> Int -> (# Int#, Int# #)
pattern Escape q code <- (# boxInt -> q, boxInt -> code #)

matchEscape :: (# Int#, Int# #) -> (Int, Int)
matchEscape (Escape q code) = (q, code)

matchChainedUnboxed :: (# Int#, Int# #) -> Int
matchChainedUnboxed (# boxInt -> doubleInt -> a, boxInt -> b #) = a + b

matchUnboxedSum :: (# Int# | Int# #) -> String
matchUnboxedSum (# boxInt -> n | #) = "L:" ++ show n
matchUnboxedSum (# | boxInt -> n #) = "R:" ++ show n

-- 2. RequiredTypeArguments (dnsbase withNat16 + general cases)
withNat16 :: forall r. Int -> (forall n. (KnownNat n, CmpNat n 65536 ~ 'LT) => SNat n -> r) -> r
withNat16 i f = withSomeSNat (fromIntegral i) go
  where
    go :: forall n. SNat n -> r
    go sn@SNat = case magic n of Refl -> f sn
    magic :: forall n -> CmpNat n 65536 :~: 'LT
    magic _ = unsafeCoerce Refl

natToWord16 :: forall (n :: Nat) -> KnownNat n => Word16
natToWord16 n = fromIntegral $ natVal' @n proxy#

forwardNat :: forall (n :: Nat) -> KnownNat n => Word16
forwardNat n = natToWord16 n

type family Len (xs :: [Type]) :: Nat where
  Len '[] = 0
  Len (_ ': xs) = 1 + Len xs

lenT :: forall (xs :: [Type]) -> KnownNat (Len xs) => Int
lenT xs = fromIntegral (natVal' @(Len xs) proxy#)

showT :: forall a -> Typeable a => String
showT a = show (typeRep (Proxy @a))

usePoly :: (forall a -> a -> a) -> (Int, Bool)
usePoly f = (f Int 7, f Bool True)

idVis :: forall a -> a -> a
idVis _ x = x

-- Kind-level visible dependent quantification still works alongside RequiredTypeArguments
type Tagged :: forall k -> k -> Type
data Tagged k a where
  MkTagged :: Int -> Tagged k a

unTag :: Tagged k a -> Int
unTag (MkTagged n) = n

main :: IO ()
main = do
  print (matchEscape (# 3#, 42# #))
  print (matchChainedUnboxed (# 5#, 7# #))
  putStrLn (matchUnboxedSum (# 11# | #))
  putStrLn (matchUnboxedSum (# | 22# #))
  print (withNat16 53 (\(_ :: SNat n) -> natToWord16 n))
  print (natToWord16 123)
  print (forwardNat 456)
  let lamNat :: forall (n :: Nat) -> KnownNat n => Word16
      lamNat = \n -> natToWord16 n
  print (lamNat 789)
  print (lenT [], lenT [Int], lenT [Int, Bool])
  putStrLn (showT Int)
  putStrLn (showT (Maybe Int))
  putStrLn (showT (Either Int Bool))
  print (usePoly idVis)
  print (usePoly (\_ x -> x))
  print (unTag (MkTagged 99 :: Tagged Type Int))
