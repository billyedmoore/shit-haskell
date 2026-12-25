{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
module UseClos
  ( useClos
  ) where

import ClosVal (MonadReader (..), Signature (..), Val (..))
import Value (MonadEval (..))

newtype ClosM a = ClosM { runClosM :: a }

instance Functor ClosM where
  fmap f (ClosM x) = ClosM (f x)

instance Applicative ClosM where
  pure = ClosM
  ClosM f <*> ClosM x = ClosM (f x)

instance Monad ClosM where
  ClosM x >>= f = f x

instance Signature Val Int where
  applySig k (CVal h n) = CVal (h + k) n

instance MonadReader Int ClosM where
  askSig = ClosM 20

-- Does NOT import MonoVal; relies on functional dependency improvement
-- (`m -> val`, `m -> env`, `val -> head`) resolving uniquely to ClosVal's instance
-- even after MonoVal has already been compiled in the same `--make` session.
useClos :: String
useClos = show (runClosM (eval [] 7))
