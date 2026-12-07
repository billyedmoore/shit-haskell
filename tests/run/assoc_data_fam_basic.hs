{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Main where

import Data.Kind (Type)

-- 1. Basic associated data & data family + newtype & newtype instance + deriving + records
class Container a where
  data Entry a
  data family Tag a
  mkEntry :: a -> Entry a
  readEntry :: Entry a -> a
  mkTag :: a -> Tag a

instance Container Int where
  data Entry Int = IntEntry { entryVal :: Int, entryLabel :: String }
    deriving (Eq, Show)
  newtype instance Tag Int = IntTag Int
    deriving (Eq, Ord, Show, Num)
  mkEntry n = IntEntry { entryVal = n, entryLabel = "int" }
  readEntry e = entryVal e
  mkTag n = IntTag (n + 1)

instance Container Bool where
  newtype Entry Bool = BoolEntry Bool
    deriving (Eq, Show)
  data Tag Bool = TagTrue | TagFalse
    deriving (Eq, Ord, Show)
  mkEntry = BoolEntry
  readEntry (BoolEntry b) = b
  mkTag True  = TagTrue
  mkTag False = TagFalse

-- 2. Infix associated data family (MemoTrie style)
infixr 0 :->:

class HasTrie a where
  data a :->: b
  trie   :: (a -> b) -> (a :->: b)
  untrie :: (a :->: b) -> (a -> b)

instance HasTrie Bool where
  data Bool :->: b = BoolTrie b b
    deriving (Eq, Show)
  trie f = BoolTrie (f False) (f True)
  untrie (BoolTrie f _) False = f
  untrie (BoolTrie _ t) True  = t

instance (HasTrie a, HasTrie b) => HasTrie (a, b) where
  newtype (a, b) :->: c = PairTrie (a :->: (b :->: c))
  trie f = PairTrie (trie (\a -> trie (\b -> f (a, b))))
  untrie (PairTrie t) (a, b) = untrie (untrie t a) b

-- 3. GADT syntax in associated data instance + deriving Functor
class Boxed a where
  data Box a :: Type -> Type

instance Boxed Int where
  data Box Int b = BoxInt b
    deriving (Eq, Show, Functor)

instance Boxed Char where
  data Box Char b where
    BoxChar :: Int -> b -> Box Char b

unBoxChar :: Box Char b -> (Int, b)
unBoxChar (BoxChar n x) = (n, x)

-- Non-eta-reduced extra argument
instance Boxed Bool where
  data Box Bool Int = BoolIntBox Int
    deriving (Eq, Show)

-- 4. Explicit forall on associated data instance
class Wrap a where
  data WData a :: Type -> Type

instance forall a. Wrap (Maybe a) where
  data forall b. WData (Maybe a) b = WData (Maybe a) b
    deriving (Eq, Show)

-- 5. Recursive GMap-style nested instances
class GMapKey k where
  data GMap k :: Type -> Type
  gempty  :: GMap k v
  glookup :: k -> GMap k v -> Maybe v
  ginsert :: k -> v -> GMap k v -> GMap k v

instance GMapKey Bool where
  data GMap Bool v = GMapBool (Maybe v) (Maybe v)
  gempty = GMapBool Nothing Nothing
  glookup False (GMapBool f _) = f
  glookup True  (GMapBool _ t) = t
  ginsert False v (GMapBool _ t) = GMapBool (Just v) t
  ginsert True  v (GMapBool f _) = GMapBool f (Just v)

instance (GMapKey a, GMapKey b) => GMapKey (Either a b) where
  data GMap (Either a b) v = GMapEither (GMap a v) (GMap b v)
  gempty = GMapEither gempty gempty
  glookup (Left a)  (GMapEither l _) = glookup a l
  glookup (Right b) (GMapEither _ r) = glookup b r
  ginsert (Left a)  v (GMapEither l r) = GMapEither (ginsert a v l) r
  ginsert (Right b) v (GMapEither l r) = GMapEither l (ginsert b v r)

main :: IO ()
main = do
  let e1 = mkEntry (41 :: Int)
      e2 = e1 { entryVal = entryVal e1 + 1, entryLabel = "updated" }
  print (readEntry e1, readEntry e2, e1 == e2, e2)
  let t1 = mkTag (9 :: Int)
      t2 = t1 + 5
  print (t1, t2, t1 < t2)
  print (readEntry (mkEntry True), mkTag False, mkTag True == TagTrue)

  let bt = trie (\b -> if b then 10 else 20 :: Int)
  print (bt, untrie bt False, untrie bt True)
  let pt = trie (\(a, b) -> if a then (if b then "TT" else "TF") else (if b then "FT" else "FF"))
  print (untrie pt (False, False), untrie pt (False, True), untrie pt (True, False), untrie pt (True, True))

  print (fmap (+ (1 :: Int)) (BoxInt 99))
  print (unBoxChar (BoxChar 7 "hi"))
  print (BoolIntBox 123)
  print (WData (Just (5 :: Int)) "ok")

  let m0 = gempty :: GMap (Either Bool Bool) String
      m1 = ginsert (Left True) "LT" (ginsert (Right False) "RF" m0)
  print (glookup (Left True) m1, glookup (Left False) m1, glookup (Right False) m1)
