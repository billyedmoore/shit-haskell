{-# LANGUAGE TypeFamilies, FlexibleInstances, RankNTypes #-}
import Data.Functor.Identity

class Wrapped s where
  type Unwrapped s
  _Wrapped' :: (Unwrapped s -> Identity (Unwrapped s)) -> s -> Identity s
  _Unwrapped' :: (s -> Identity s) -> Unwrapped s -> Identity (Unwrapped s)

_Unwrapping' :: Wrapped s => (Unwrapped s -> s) -> ((s -> Identity s) -> Unwrapped s -> Identity (Unwrapped s))
_Unwrapping' _ = _Unwrapped'

over :: ((a -> Identity b) -> s -> Identity t) -> (a -> b) -> s -> t
over l f = runIdentity . l (Identity . f)

newtype TransInv t = TransInv { unTransInv :: t } deriving (Show, Eq)

instance Wrapped (TransInv t) where
  type Unwrapped (TransInv t) = t
  _Wrapped' f (TransInv t) = TransInv <$> f t
  _Unwrapped' f t = unTransInv <$> f (TransInv t)

class Qualifiable q where
  qfn :: q -> q

instance Qualifiable Int where
  qfn = (+ 1)

-- Mirrors diagrams-core's Diagrams.Core.Names (`TransInv` instance):
-- unifying `(Unwrapped b0 -> b0)` with `(t0 -> TransInv t0)` yields
-- `b0 ~ TransInv (Unwrapped b0)`, which must flatten `Unwrapped b0` to a
-- fresh meta so `b0 := TransInv fm` allows `Unwrapped b0` to reduce to `fm`.
instance Qualifiable a => Qualifiable (TransInv a) where
  qfn = over (_Unwrapping' TransInv) qfn

-- Non-looping runtime use of `_Unwrapping' TransInv` exercising the same
-- `b0 ~ TransInv (Unwrapped b0)` flattening path.
bumpThroughTransInv :: Int -> Int
bumpThroughTransInv = over (_Unwrapping' TransInv) (\(TransInv n) -> TransInv (n * 2 + 1))

-- Flattening where reducing the family immediately determines the fresh meta (`Elem (Box a) = Int`).
newtype Box a = Box { unBox :: a } deriving (Show, Eq)
type family Elem a
type instance Elem (Box a) = Int

withBox :: (Elem m -> m) -> (m -> m) -> m -> m
withBox _ f x = f x

main :: IO ()
main = do
  print (bumpThroughTransInv 20)
  print (over (_Unwrapping' TransInv) (\(TransInv s) -> TransInv (s ++ "!")) "ok")
  print (withBox Box (\(Box n) -> Box (n + 5)) (Box 37))
