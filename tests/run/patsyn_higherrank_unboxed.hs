{-# LANGUAGE PatternSynonyms, RankNTypes, UnboxedTuples, MagicHash #-}
module Main where

import GHC.Exts

-- Minimized from puresat-0.1.0.1 lib/EST.hs:31:
-- Pattern synonym whose signature has a higher-rank unboxed-tuple argument
-- referencing free outer type variables e, s, a.
newtype EST e s a = UnsafeEST (forall r. (# e -> r, State# s #) -> (# State# s, a #))

pattern EST :: (forall r. (# e -> r, State# s #) -> (# State# s, a #)) -> EST e s a
pattern EST f = UnsafeEST f

runEST :: (forall s. EST e s a) -> a
runEST (EST f) = case f (# \_ -> error "err", realWorld# #) of
  (# _, a #) -> a

pureEST :: a -> EST e s a
pureEST a = EST (\(# _, s #) -> (# s, a #))

main :: IO ()
main = print (runEST (pureEST (42 :: Int)))
