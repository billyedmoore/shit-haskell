{-# LANGUAGE DataKinds, DeriveDataTypeable, DerivingStrategies, ExistentialQuantification,
             KindSignatures, PolyKinds, RankNTypes, ScopedTypeVariables,
             StandaloneDeriving, TypeApplications, UndecidableInstances #-}
-- Higher-kinded and poly-kinded newtype `Typeable` deriving (as in `data-fix`:
-- `deriving instance Typeable Fix`), plus `Data (Fix f)` and runtime `TypeRep` checks.
module Main where

import Data.Data (Data, dataTypeName, dataTypeOf, toConstr)
import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import Data.Typeable (typeOf)
import Type.Reflection (Typeable, typeRep, typeRepKind)

newtype Fix f = Fix { unFix :: f (Fix f) }
deriving instance Typeable Fix
deriving instance (Typeable f, Data (f (Fix f))) => Data (Fix f)

newtype Mu f = Mu { unMu :: forall a. (f a -> a) -> a }
deriving instance Typeable Mu

data Nu f = forall a. Nu (a -> f a) a
deriving instance Typeable Nu

newtype FixInline f = FixInline (f (FixInline f)) deriving (Typeable)

newtype FixStock f = FixStock (f (FixStock f))
deriving stock instance Typeable FixStock

newtype PolyWrap (f :: k -> Type) (a :: k) = PolyWrap (f a) deriving (Typeable)

newtype PolyFix (f :: (k -> Type) -> k -> Type) (a :: k) = PolyFix (f (PolyFix f) a)
deriving instance Typeable PolyFix

data HigherF (r :: k -> Type) (a :: k) = HStop | HStep (r a)

main :: IO ()
main = do
  let fx :: Fix Maybe
      fx = Fix (Just (Fix Nothing))
  putStrLn (show (typeRep @Fix) ++ " :: " ++ show (typeRepKind (typeRep @Fix)))
  putStrLn (show (typeRep @(Fix Maybe)) ++ " :: " ++ show (typeRepKind (typeRep @(Fix Maybe))))
  print (typeOf fx)
  putStrLn (dataTypeName (dataTypeOf fx) ++ " " ++ show (toConstr fx))
  putStrLn (show (typeRep @Mu) ++ " :: " ++ show (typeRepKind (typeRep @Mu)))
  putStrLn (show (typeRep @(Mu Maybe)) ++ " :: " ++ show (typeRepKind (typeRep @(Mu Maybe))))
  putStrLn (show (typeRep @Nu) ++ " :: " ++ show (typeRepKind (typeRep @Nu)))
  putStrLn (show (typeRep @(Nu Maybe)) ++ " :: " ++ show (typeRepKind (typeRep @(Nu Maybe))))
  putStrLn (show (typeRep @(FixInline Maybe)))
  putStrLn (show (typeRep @(FixStock Maybe)))
  putStrLn (show (typeRep @(PolyWrap Maybe Int)) ++ " :: " ++ show (typeRepKind (typeRep @(PolyWrap Maybe Int))))
  putStrLn (show (typeRep @(PolyWrap Proxy 'True)) ++ " :: " ++ show (typeRepKind (typeRep @(PolyWrap Proxy 'True))))
  putStrLn (show (typeRep @(PolyFix HigherF Int)) ++ " :: " ++ show (typeRepKind (typeRep @(PolyFix HigherF Int))))
  putStrLn (show (typeRep @(PolyFix HigherF 'True)) ++ " :: " ++ show (typeRepKind (typeRep @(PolyFix HigherF 'True))))
