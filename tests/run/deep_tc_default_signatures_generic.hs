{-# LANGUAGE DefaultSignatures, DeriveAnyClass, DeriveGeneric, FlexibleContexts, FlexibleInstances, TypeOperators #-}
module Main where

import GHC.Generics

class MyEq a where
  myEq :: a -> a -> Bool
  default myEq :: (Generic a, GEq (Rep a)) => a -> a -> Bool
  myEq x y = geq (from x) (from y)

class GEq f where
  geq :: f p -> f p -> Bool

instance GEq U1 where
  geq U1 U1 = True

instance MyEq c => GEq (K1 i c) where
  geq (K1 a) (K1 b) = myEq a b

instance GEq f => GEq (M1 i t f) where
  geq (M1 a) (M1 b) = geq a b

instance (GEq a, GEq b) => GEq (a :+: b) where
  geq (L1 x) (L1 y) = geq x y
  geq (R1 x) (R1 y) = geq x y
  geq _      _      = False

instance (GEq a, GEq b) => GEq (a :*: b) where
  geq (a1 :*: b1) (a2 :*: b2) = geq a1 a2 && geq b1 b2

instance MyEq Int where myEq = (==)
instance MyEq Bool where myEq = (==)
instance MyEq Char where myEq = (==)
instance MyEq a => MyEq [a] where
  myEq []       []       = True
  myEq (x : xs) (y : ys) = myEq x y && myEq xs ys
  myEq _        _        = False

class Pretty a where
  pretty :: a -> String
  default pretty :: (Generic a, GPretty (Rep a)) => a -> String
  pretty x = gpretty (from x)

class GPretty f where
  gpretty :: f p -> String

instance GPretty U1 where
  gpretty U1 = ""

instance Pretty c => GPretty (K1 i c) where
  gpretty (K1 c) = pretty c

instance GPretty f => GPretty (M1 D d f) where
  gpretty (M1 x) = gpretty x

instance (Constructor c, GPretty f) => GPretty (M1 C c f) where
  gpretty m@(M1 x) =
    let body = gpretty x
    in if null body then conName m else conName m ++ "{" ++ body ++ "}"

instance (Selector s, GPretty f) => GPretty (M1 S s f) where
  gpretty m@(M1 x) =
    let sn = selName m
    in if null sn then gpretty x else sn ++ ":" ++ gpretty x

instance (GPretty a, GPretty b) => GPretty (a :+: b) where
  gpretty (L1 x) = gpretty x
  gpretty (R1 y) = gpretty y

instance (GPretty a, GPretty b) => GPretty (a :*: b) where
  gpretty (x :*: y) = gpretty x ++ "," ++ gpretty y

instance Pretty Int where pretty = show
instance Pretty Bool where pretty = show
instance Pretty String where pretty = show

data Config = Config
  { cfgHost :: String
  , cfgPort :: Int
  , cfgTls  :: Bool
  } deriving (Generic, MyEq, Pretty)

data Event
  = Start
  | Connect Config
  | ErrorCode Int String
  deriving (Generic, MyEq, Pretty)

main :: IO ()
main = do
  let c1 = Config "localhost" 8080 True
      c2 = Config "localhost" 8080 True
      c3 = Config "localhost" 9090 False
      e1 = Connect c1
      e2 = ErrorCode 404 "missing"
  print (myEq c1 c2, myEq c1 c3, myEq Start Start, myEq Start e1)
  putStrLn (pretty Start)
  putStrLn (pretty e1)
  putStrLn (pretty e2)
