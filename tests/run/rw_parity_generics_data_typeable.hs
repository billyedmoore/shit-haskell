{-# LANGUAGE DeriveGeneric, DeriveDataTypeable, TypeOperators, FlexibleContexts, ScopedTypeVariables #-}
module Main where

import Data.Data (Data (..), dataTypeConstrs, dataTypeOf, gmapT, toConstr)
import Data.Maybe (fromMaybe)
import Data.Typeable (Typeable, (:~:) (..), cast, eqT, typeOf)
import GHC.Generics

class GCount f where
  gcount :: f p -> Int

instance GCount U1 where
  gcount U1 = 0

instance GCount (K1 i c) where
  gcount (K1 _) = 1

instance GCount f => GCount (M1 i t f) where
  gcount (M1 x) = gcount x

instance (GCount a, GCount b) => GCount (a :*: b) where
  gcount (a :*: b) = gcount a + gcount b

instance (GCount a, GCount b) => GCount (a :+: b) where
  gcount (L1 a) = gcount a
  gcount (R1 b) = gcount b

fieldCount :: (Generic a, GCount (Rep a)) => a -> Int
fieldCount = gcount . from

class GSer f where
  gser :: f p -> [String]

instance GSer U1 where
  gser U1 = []

instance Show c => GSer (K1 i c) where
  gser (K1 x) = [show x]

instance (Constructor c, GSer f) => GSer (C1 c f) where
  gser m@(M1 x) = conName m : gser x

instance GSer f => GSer (D1 d f) where
  gser (M1 x) = gser x

instance GSer f => GSer (S1 s f) where
  gser (M1 x) = gser x

instance (GSer a, GSer b) => GSer (a :*: b) where
  gser (a :*: b) = gser a ++ gser b

instance (GSer a, GSer b) => GSer (a :+: b) where
  gser (L1 a) = gser a
  gser (R1 b) = gser b

genericSer :: (Generic a, GSer (Rep a)) => a -> [String]
genericSer = gser . from

data Item
  = EmptyItem
  | Scalar Int String
  | PairItem { leftVal :: Int, rightVal :: Bool, extra :: Int }
  deriving (Eq, Show, Generic, Data, Typeable)

mkT :: (Typeable a, Typeable b) => (b -> b) -> a -> a
mkT f x = fromMaybe x (cast x >>= cast . f)

newtype ConstInt a = ConstInt { getConstInt :: Int }

childCount :: Data a => a -> Int
childCount = getConstInt . gfoldl (\(ConstInt n) _ -> ConstInt (n + 1)) (\_ -> ConstInt 0)

checkEqT :: forall a b. (Typeable a, Typeable b) => a -> b -> Bool
checkEqT _ _ = case eqT :: Maybe (a :~: b) of
  Just Refl -> True
  Nothing   -> False

main :: IO ()
main = do
  let items = [EmptyItem, Scalar 5 "hi", PairItem 10 True 20]
  print (map fieldCount items)
  print (map genericSer items)

  -- Typeable cast / eqT / typeOf
  print (cast (42 :: Int) :: Maybe Int, cast (42 :: Int) :: Maybe String)
  print (checkEqT (1 :: Int) (2 :: Int), checkEqT (1 :: Int) True)
  print (show (typeOf (PairItem 1 False 2)))

  -- Data.Data gmapT / gfoldl / toConstr / dataTypeConstrs
  let bumped = map (gmapT (mkT (+ (100 :: Int)))) items
  print bumped
  print (map childCount items)
  print (map toConstr items)
  print (dataTypeConstrs (dataTypeOf EmptyItem))
