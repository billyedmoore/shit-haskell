{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE MultiParamTypeClasses #-}
module Value
  ( MonadEval (..)
  ) where

class (Eq head, Ord head, Functor m, Applicative m, Monad m) =>
    MonadEval head val env m | val -> head, m -> val, m -> env where
  eval :: env -> head -> m val
