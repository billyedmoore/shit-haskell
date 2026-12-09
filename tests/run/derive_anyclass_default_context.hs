{-# LANGUAGE DeriveAnyClass, DeriveGeneric, DefaultSignatures, FlexibleContexts, TypeOperators, DerivingStrategies, QuantifiedConstraints, MultiParamTypeClasses, FlexibleInstances #-}
-- DeriveAnyClass infers an instance's context from the class's default signatures:
-- `Size1 (V e)` needs `Size e` (from the `K1 e` field and the quantified superclass), not `Size1 e`.
import GHC.Generics

class Size a where
  size :: a -> Int
  default size :: (Generic a, GSize (Rep a)) => a -> Int
  size = gsize . from

class GSize f where gsize :: f p -> Int
instance GSize U1 where gsize _ = 0
instance (GSize f, GSize g) => GSize (f :+: g) where
  gsize (L1 x) = gsize x
  gsize (R1 y) = gsize y
instance (GSize f, GSize g) => GSize (f :*: g) where gsize (x :*: y) = gsize x + gsize y
instance Size c => GSize (K1 i c) where gsize (K1 x) = size x
instance GSize f => GSize (M1 i t f) where gsize (M1 x) = gsize x

instance Size Int where size _ = 1
instance Size Char where size _ = 2

class (forall a. Size a => Size (f a)) => Size1 f where
  size1 :: (a -> Int) -> f a -> Int
  default size1 :: (Generic1 f, GSize1 (Rep1 f)) => (a -> Int) -> f a -> Int
  size1 h = gsize1 h . from1

class GSize1 f where gsize1 :: (a -> Int) -> f a -> Int
instance GSize1 Par1 where gsize1 h (Par1 a) = h a
instance Size c => GSize1 (K1 i c) where gsize1 _ (K1 c) = size c
instance GSize1 U1 where gsize1 _ _ = 0
instance (GSize1 f, GSize1 g) => GSize1 (f :+: g) where
  gsize1 h (L1 x) = gsize1 h x
  gsize1 h (R1 y) = gsize1 h y
instance (GSize1 f, GSize1 g) => GSize1 (f :*: g) where gsize1 h (x :*: y) = gsize1 h x + gsize1 h y
instance GSize1 f => GSize1 (M1 i t f) where gsize1 h (M1 x) = gsize1 h x

data V e a = Failure e | Success a
  deriving stock (Generic, Generic1)
  deriving anyclass (Size, Size1)

data P e a = P e a e
  deriving stock (Generic, Generic1)
  deriving anyclass (Size, Size1)

-- A default signature constraint mixing the method's own variable `m` with the class's.
class Walk a where
  walk :: Monad m => (Int -> m ()) -> a -> m ()
  default walk :: (Generic a, GWalk m (Rep a), Monad m) => (Int -> m ()) -> a -> m ()
  walk k = gwalk k . from

class GWalk m f where gwalk :: (Int -> m ()) -> f p -> m ()
instance (Monad m, Walk c) => GWalk m (K1 i c) where gwalk k (K1 c) = walk k c
instance GWalk m f => GWalk m (M1 i t f) where gwalk k (M1 x) = gwalk k x
instance (Monad m, GWalk m f, GWalk m g) => GWalk m (f :*: g) where gwalk k (x :*: y) = gwalk k x >> gwalk k y
instance Walk Int where walk k n = k n

data W e = W e e
  deriving stock Generic
  deriving anyclass Walk

main :: IO ()
main = do
  print (size (Failure 3 :: V Int Char), size (Success 'x' :: V Int Char))
  print (size1 (const 10) (Success 'x' :: V Int Char), size1 (const 10) (Failure 5 :: V Int Char))
  print (size1 (const 10) (P 'a' () 'b'))
  walk print (W 1 2 :: W Int)
