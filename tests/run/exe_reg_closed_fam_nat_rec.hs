{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
-- Regression test for closed type family Nat recursion (variant-1.0.3 Index'):
-- partial_family_reduce must not eta-reduce unsaturated prefixes of closed type
-- families before TypeNats arithmetic arguments normalize.
module Main where

import Data.Proxy (Proxy (..))
import Data.Typeable (Typeable, typeRep)
import GHC.TypeLits (ErrorMessage (..), Nat, TypeError, type (-))

type family Index' (n :: Nat) (l :: [k]) (l2 :: [k]) :: k where
  Index' 0 (x ': _)  _  = x
  Index' n (_ ': xs) l2 = Index' (n - 1) xs l2
  Index' n '[]       l2 = TypeError
    ( 'Text "Index " ':<>: 'ShowType n ':<>: 'Text " out of bounds for " ':<>: 'ShowType l2 )

type family Index (n :: Nat) (l :: [k]) :: k where
  Index n l = Index' n l l

showIndex :: forall n xs. Typeable (Index n xs) => String
showIndex = show (typeRep (Proxy @(Index n xs)))

asIndex0 :: Index 0 '[Int, Bool, String] -> Int
asIndex0 x = x

asIndex1 :: Index 1 '[Bool, Int] -> Int
asIndex1 x = x

asIndex2 :: Index 2 '[Char, Bool, String] -> String
asIndex2 x = x

-- Mirrors Data.Variant's `toVariantAt @1 :: a -> Variant '[b, a]` shape:
pickSecond :: forall b a. Index 1 '[b, a] -> a
pickSecond x = x

pickThird :: forall c b a. Index 2 '[c, b, a] -> a
pickThird x = x

main :: IO ()
main = do
  putStrLn (showIndex @0 @'[Int, Bool, Char])
  putStrLn (showIndex @1 @'[Int, Bool, Char])
  putStrLn (showIndex @2 @'[Int, Bool, Char])
  print (asIndex0 10)
  print (asIndex1 20)
  putStrLn (asIndex2 "ok")
  print (pickSecond @Bool (42 :: Int))
  putStrLn (pickThird @Int @Bool "third")
