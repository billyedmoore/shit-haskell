{-# LANGUAGE DeriveDataTypeable, DeriveTraversable, DataKinds, KindSignatures #-}
-- Like ordered-containers: hand-written instances that need `Ord k`.
module OMapLib where
import Data.Data
import qualified Data.Map as M

data IndexPreference = L | R deriving (Data)
newtype Bias (dir :: IndexPreference) a = Bias { unbiased :: a }
  deriving (Data, Eq, Foldable, Functor, Ord, Read, Show, Traversable)

data OM k v = OM (M.Map k Int) (M.Map Int (k, v))
instance (Eq k, Eq v) => Eq (OM k v) where _ == _ = True
instance (Ord k, Ord v) => Ord (OM k v) where compare _ _ = EQ
instance (Show k, Show v) => Show (OM k v) where show (OM _ m) = "OM " ++ show (M.elems m)
instance (Ord k, Read k, Read v) => Read (OM k v) where readsPrec _ _ = []
instance Functor (OM k) where fmap f (OM a b) = OM a (fmap (fmap f) b)
instance Foldable (OM k) where foldr f z (OM _ b) = foldr (f . snd) z b
instance Ord k => Traversable (OM k) where
  traverse f (OM a b) = OM a <$> traverse (\(k, v) -> (,) k <$> f v) b
instance (Data k, Data a, Ord k) => Data (OM k a) where
  gfoldl _ z m = z m
  gunfold _ _ = undefined
  toConstr _ = undefined
  dataTypeOf _ = mkNoRepType "OM"

fromList :: Ord k => [(k, v)] -> OM k v
fromList kvs = OM (M.fromList (zip (map fst kvs) [0 ..])) (M.fromList (zip [0 ..] kvs))
