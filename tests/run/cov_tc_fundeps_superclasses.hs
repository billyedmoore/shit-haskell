{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies, FlexibleInstances, FlexibleContexts, UndecidableInstances #-}
module Main where

-- Bidirectional fundep
class BiMap a b | a -> b, b -> a where
  toB :: a -> b
  fromB :: b -> a

instance BiMap Int Bool where
  toB n = n /= 0
  fromB b = if b then 1 else 0

instance BiMap Char String where
  toB c = [c]
  fromB (c:_) = c
  fromB [] = '?'

-- Chained fundeps + superclass
class KeyOf c k | c -> k where
  keys :: c -> [k]

class KeyOf c k => Lookup c k v | c -> v where
  lookupVal :: k -> c -> Maybe v

newtype Assoc k v = Assoc [(k, v)]

instance KeyOf (Assoc k v) k where
  keys (Assoc xs) = map fst xs

instance Eq k => Lookup (Assoc k v) k v where
  lookupVal k (Assoc xs) = lookup k xs

-- Polymorphic function relying on fundep improvement
lookupTwice :: (Lookup c k v, Num v) => k -> c -> Maybe v
lookupTwice k c = fmap (* 2) (lookupVal k c)

main :: IO ()
main = do
  print (toB (5 :: Int), fromB True, fromB False)
  print (toB 'z', fromB "hello")
  let m = Assoc [("a", 10 :: Int), ("b", 25)]
  print (keys m, lookupVal "a" m, lookupTwice "b" m, lookupTwice "c" m)
