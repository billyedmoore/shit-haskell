{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE UndecidableInstances #-}
module MonoVal
  ( Val (..)
  , Head
  , Env
  , Signature (..)
  , MonadState (..)
  ) where

import Value (MonadEval (..))

data Val = MVal String Int
  deriving (Eq, Show)

type Head = String
type Env = [(Int, Val)]

class Signature v sig where
  emptySig :: sig -> v -> v

class Monad m => MonadState sig m | m -> sig where
  getSig :: m sig

-- Non-orphan instance (Val is defined in MonoVal) whose polymorphic `m`
-- parameter determines `Val` and `Env` via `m -> val, m -> env`.
instance (Applicative m, Monad m, Signature Val sig, MonadState sig m) =>
    MonadEval Head Val Env m where
  eval env h = do
    sig <- getSig
    let n = length env
    pure (emptySig sig (MVal h n))
