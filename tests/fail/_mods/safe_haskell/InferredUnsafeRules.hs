{-# LANGUAGE Haskell2010 #-}
module InferredUnsafeRules (f) where

{-# NOINLINE f #-}
f :: Int -> Int
f x = x + 1

{-# RULES "f/id" forall x. f x = x #-}
