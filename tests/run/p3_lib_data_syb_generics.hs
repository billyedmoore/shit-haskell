{-# LANGUAGE DeriveDataTypeable, DeriveGeneric, FlexibleContexts, FlexibleInstances, RankNTypes, ScopedTypeVariables, TypeOperators #-}
module Main where

import Data.Data
import Data.Typeable (cast)
import GHC.Generics
import GHC.Stack

-- Covers Data.Data SYB (gmapT, gmapQ, gfoldl, gunfold, toConstr, fromConstr,
-- dataTypeConstrs, cast), GHC.Generics (Rep-based gSize/gShow), and GHC.Stack.

data Expr
  = Lit Int
  | Var String
  | Add Expr Expr
  | Neg Expr
  deriving (Eq, Show, Data, Typeable, Generic)

-- SYB generic transformation: bottom-up everywhere
everywhereT :: (forall a. Data a => a -> a) -> (forall a. Data a => a -> a)
everywhereT f = f . gmapT (everywhereT f)

mkT :: (Typeable a, Typeable b) => (b -> b) -> a -> a
mkT f x = case cast x of
  Just y  -> case cast (f y) of Just z -> z; Nothing -> x
  Nothing -> x

-- SYB generic query: everything
everythingQ :: (r -> r -> r) -> (forall a. Data a => a -> r) -> (forall a. Data a => a -> r)
everythingQ combine q x = foldl combine (q x) (gmapQ (everythingQ combine q) x)

mkQ :: (Typeable a, Typeable b) => r -> (b -> r) -> a -> r
mkQ def f x = case cast x of Just y -> f y; Nothing -> def

-- GHC.Generics generic node counter
class GSize f where
  gsize :: f p -> Int

instance GSize U1 where gsize U1 = 0
instance GSize (K1 i c) where gsize _ = 1
instance GSize f => GSize (M1 i t f) where gsize (M1 x) = gsize x
instance (GSize f, GSize g) => GSize (f :*: g) where gsize (a :*: b) = gsize a + gsize b
instance (GSize f, GSize g) => GSize (f :+: g) where
  gsize (L1 a) = gsize a
  gsize (R1 b) = gsize b

shallowFields :: (Generic a, GSize (Rep a)) => a -> Int
shallowFields = gsize . from

-- HasCallStack propagation
innerStack :: HasCallStack => Int -> [String]
innerStack _ = map fst (getCallStack callStack)

outerStack :: HasCallStack => Int -> [String]
outerStack n = innerStack (n + 1)

main :: IO ()
main = do
  let e = Add (Lit 3) (Neg (Add (Var "x") (Lit 7)))
      eInc = everywhereT (mkT (\(n :: Int) -> n + 1)) e
      litSum = everythingQ (+) (mkQ (0 :: Int) (\x -> case x of Lit n -> n; _ -> 0)) e
      vars = everythingQ (++) (mkQ ([] :: [String]) (\x -> case x of Var s -> [s]; _ -> [])) e
      conNames = map showConstr (dataTypeConstrs (dataTypeOf e))
  print eInc
  print (litSum, vars)
  print (showConstr (toConstr e), conNames)
  -- gunfold / fromConstr roundtrip for a nullary constructor
  let bTrue = fromConstr (toConstr True) :: Bool
  print bTrue
  -- GHC.Generics shallow field counts
  print (shallowFields (Lit 1), shallowFields (Add (Lit 1) (Lit 2)), shallowFields (Neg (Lit 3)))
  -- HasCallStack frames
  print (outerStack 5)
