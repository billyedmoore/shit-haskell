{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE UndecidableInstances #-}
module ClosVal
  ( Val (..)
  , Head
  , Env
  , Signature (..)
  , MonadReader (..)
  ) where

import Value (MonadEval (..))

data Val = CVal Int Int
  deriving (Eq, Show)

type Head = Int
type Env = [(Int, Val)]

class Signature v sig where
  applySig :: sig -> v -> v

class Monad m => MonadReader sig m | m -> sig where
  askSig :: m sig

-- Sibling non-orphan instance (Val is defined in ClosVal). ClosVal does NOT
-- import MonoVal, so MonoVal's MonadEval instance must not be visible here.
instance (Applicative m, Monad m, Signature Val sig, MonadReader sig m) =>
    MonadEval Head Val Env m where
  eval env h = do
    sig <- askSig
    let n = length env
    pure (applySig sig (CVal h n))
