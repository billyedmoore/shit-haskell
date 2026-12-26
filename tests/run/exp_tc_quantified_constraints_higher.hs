{-# LANGUAGE FlexibleContexts, QuantifiedConstraints, UndecidableInstances #-}
module Main where

newtype Fix f = Fix { unFix :: f (Fix f) }

instance (forall a. Show a => Show (f a)) => Show (Fix f) where
  showsPrec d (Fix x) = showParen (d > 10) (showString "Fix " . showsPrec 11 x)

data NatF a = ZeroF | SuccF a deriving Show

main :: IO ()
main = do
  let two :: Fix NatF
      two = Fix (SuccF (Fix (SuccF (Fix ZeroF))))
  print two
