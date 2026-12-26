{-# LANGUAGE TypeFamilies, GADTs, StandaloneDeriving, FlexibleInstances #-}
module Main where

-- Open data family with ADT, newtype, and GADT instances
data family Storage k v

data instance Storage Bool v = BoolStore (Maybe v) (Maybe v) deriving (Eq, Show)
newtype instance Storage () v = UnitStore (Maybe v) deriving (Eq, Show)
data instance Storage (Maybe k) v where
  MaybeStore :: Maybe v -> Storage k v -> Storage (Maybe k) v

-- Associated data family
class Keyed k where
  data Table k v
  emptyTbl :: Table k v
  insertTbl :: k -> v -> Table k v -> Table k v
  lookupTbl :: k -> Table k v -> Maybe v

instance Keyed Bool where
  data Table Bool v = BoolTbl (Maybe v) (Maybe v)
  emptyTbl = BoolTbl Nothing Nothing
  insertTbl False v (BoolTbl _ t) = BoolTbl (Just v) t
  insertTbl True  v (BoolTbl f _) = BoolTbl f (Just v)
  lookupTbl False (BoolTbl f _) = f
  lookupTbl True  (BoolTbl _ t) = t

instance (Keyed a, Keyed b) => Keyed (a, b) where
  newtype Table (a, b) v = PairTbl (Table a (Table b v))
  emptyTbl = PairTbl emptyTbl
  insertTbl (a, b) v (PairTbl t) =
    let inner = maybe emptyTbl id (lookupTbl a t)
    in PairTbl (insertTbl a (insertTbl b v inner) t)
  lookupTbl (a, b) (PairTbl t) = lookupTbl a t >>= lookupTbl b

main :: IO ()
main = do
  let s1 = BoolStore (Just "no") (Just "yes")
      s2 = UnitStore (Just (99 :: Int))
      s3 = MaybeStore (Just 1) (UnitStore (Just (2 :: Int)))
  print (s1, s2)
  case s3 of
    MaybeStore a (UnitStore b) -> print (a, b)
  let tb = insertTbl True "T" (insertTbl False "F" emptyTbl)
  print (lookupTbl False tb, lookupTbl True tb)
  let tp = insertTbl (True, False) (42 :: Int) (insertTbl (False, True) 17 emptyTbl)
  print (lookupTbl (True, False) tp, lookupTbl (False, True) tp, lookupTbl (True, True) tp)
