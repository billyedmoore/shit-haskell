{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies, FlexibleInstances, UndecidableInstances, FlexibleContexts #-}
-- Overlapping instances chosen only once the type is known (language-c99-util's Wrap).
newtype A = A Int deriving Show
newtype B = B A deriving Show
newtype C = C B deriving Show

class Step a b | a -> b where
  step :: a -> b
instance Step A B where step = B
instance Step B C where step = C

class Wrap a b where
  wrap :: a -> b
instance {-# OVERLAPPABLE #-} (Step a b, Wrap b C) => Wrap a C where
  wrap = wrap . step
instance {-# OVERLAPPING #-} Wrap C C where
  wrap = id

toC :: A -> C
toC a = wrap a

main :: IO ()
main = print (toC (A 1), wrap (B (A 2)) :: C)
