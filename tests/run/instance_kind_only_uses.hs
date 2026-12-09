{-# LANGUAGE DataKinds, PolyKinds, GADTs, KindSignatures, FlexibleInstances,
             FlexibleContexts, UndecidableInstances, ConstraintKinds,
             UndecidableSuperClasses, ScopedTypeVariables, TypeApplications #-}
-- Instance variables of known kind still match the types used with them:
-- types declared with a kind signature, constraint tuples, kind synonyms.
import Data.Kind (Type, Constraint)
import GHC.TypeLits
import Data.Proxy

data Cmd :: Type -> Type where Get :: Cmd Int
newtype Prog (f :: Type -> Type) a = Prog (f a)
class Run m where run :: m a -> String
instance Run (Prog f) where run _ = "prog"

class c => Holds (c :: Constraint)
instance c => Holds c
shown :: Holds (Show a, Eq a) => a -> String
shown x = show x ++ show (x == x)

type Name = Symbol
class Named (s :: k) where named :: Proxy s -> String
instance KnownSymbol s => Named (s :: Name) where named p = symbolVal p

class Lift a where lift' :: a -> String
instance Show a => Lift (a -> b) where lift' _ = "fun"

main :: IO ()
main = do
  putStrLn (run (Prog Get :: Prog Cmd Int))
  putStrLn (shown 'x')
  putStrLn (named (Proxy @"hello"))
  putStrLn (lift' (id :: Int -> Int))
