{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE KindSignatures #-}

-- Regression test for parameterized-utils (cryptol):
-- Kind variables introduced in kind annotations in an instance context
-- (e.g. `l` in `TraversableFC (t :: (l -> Type) -> (k -> Type))`) must be in
-- scope for `InstanceSigs` and method bodies.

import Data.Kind (Type)

newtype Compose (s :: (k -> Type) -> Type) (t :: (l -> Type) -> (k -> Type)) (f :: l -> Type)
  = Compose (s (t f))

class TravF (t :: (k -> Type) -> Type) where
  travF :: forall (f :: k -> Type) (g :: k -> Type) m. Applicative m =>
           (forall (u :: k). f u -> m (g u)) -> t f -> m (t g)

class TravFC (t :: (l -> Type) -> (k -> Type)) where
  travFC :: forall (f :: l -> Type) (g :: l -> Type) m. Applicative m =>
            (forall (u :: l). f u -> m (g u)) -> forall (a :: k). t f a -> m (t g a)

instance ( TravF (s :: (k -> Type) -> Type)
         , TravFC (t :: (l -> Type) -> (k -> Type))
         ) => TravF (Compose s t) where
  travF :: forall (f :: l -> Type) (g :: l -> Type) m. Applicative m =>
           (forall (u :: l). f u -> m (g u))
        -> Compose s t f -> m (Compose s t g)
  travF f (Compose v) = Compose <$> travF (travFC f) v

newtype Box (f :: () -> Type) = Box (f '())
newtype Wrap (f :: Bool -> Type) (a :: ()) = Wrap (f 'True)
newtype Val (b :: Bool) = Val Int deriving Show

instance TravF Box where
  travF f (Box x) = Box <$> f x

instance TravFC Wrap where
  travFC f (Wrap x) = Wrap <$> f x

main :: IO ()
main = do
  let c :: Compose Box Wrap Val
      c = Compose (Box (Wrap (Val 41)))
  Compose (Box (Wrap (Val n))) <- travF (\(Val x) -> pure (Val (x + 1))) c
  print n
