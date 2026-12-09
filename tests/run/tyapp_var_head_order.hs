{-# LANGUAGE GADTs, RankNTypes, TypeApplications, ScopedTypeVariables, ConstraintKinds, KindSignatures, PolyKinds #-}
-- Type variables are quantified left to right, a variable head first (barbies' bpureC: `requiringDict @c`).
import Data.Kind (Type, Constraint)

data Dict c a where
  Dict :: c a => Dict c a

requiringDict :: (c a => r) -> (Dict c a -> r)
requiringDict r = \Dict -> r

newtype B f = B (f Int, f Bool)

bmap :: (forall a. f a -> g a) -> B f -> B g
bmap h (B (x, y)) = B (h x, h y)

dicts :: B (Dict Show)
dicts = B (Dict, Dict)

newtype K a = K String

pureC :: forall c f. (forall a. c a => f a) -> B (Dict c) -> B f
pureC fa ds = bmap (requiringDict @c fa) ds

main :: IO ()
main = main2 >> case pureC @Show (K "x") dicts of B (K a, K b) -> putStrLn (a ++ b)

-- Quantification order with a variable head: `m` before `a`.
wrap :: m a -> [m a]
wrap x = [x]

main2 :: IO ()
main2 = print (length (wrap @Maybe @Int (Just 1)))
