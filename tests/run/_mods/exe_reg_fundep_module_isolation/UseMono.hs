{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
module UseMono
  ( useMono
  ) where

import MonoVal (MonadState (..), Signature (..), Val (..))
import Value (MonadEval (..))

newtype MonoM a = MonoM { runMonoM :: a }

instance Functor MonoM where
  fmap f (MonoM x) = MonoM (f x)

instance Applicative MonoM where
  pure = MonoM
  MonoM f <*> MonoM x = MonoM (f x)

instance Monad MonoM where
  MonoM x >>= f = f x

instance Signature Val Int where
  emptySig k (MVal h n) = MVal h (n + k)

instance MonadState Int MonoM where
  getSig = MonoM 10

-- Relies on functional dependency improvement (`m -> val`, `m -> env`, `val -> head`)
-- with no explicit type annotation on `[]` or the result of `eval`.
useMono :: String
useMono = show (runMonoM (eval [] "mono"))
