{-# LANGUAGE TypeFamilies, TypeFamilyDependencies, DataKinds, PolyKinds, TypeOperators, NoStarIsType, UndecidableInstances, ScopedTypeVariables, TypeApplications, GADTs #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(..))
import GHC.TypeLits

type family ElemOf c :: Type
type instance ElemOf [a] = a
type instance ElemOf (Maybe a) = a

type family IsInt a :: Bool where
  IsInt Int = 'True
  IsInt a   = 'False

type family If (c :: Bool) (t :: k) (f :: k) :: k where
  If 'True  t f = t
  If 'False t f = f

class Container c where
  type Item c
  type Item c = ElemOf c
  cEmpty :: c
  cInsert :: Item c -> c -> c
  cToList :: c -> [Item c]

instance Container [a] where
  cEmpty = []
  cInsert = (:)
  cToList = id

type family Unwrap a = r | r -> a
type instance Unwrap (Maybe Int) = Int
type instance Unwrap (Either String Bool) = Bool

injectiveUse :: (Unwrap a ~ r, Show r) => a -> r -> String
injectiveUse _ r = show r

checkNat :: Integer -> Integer -> Bool
checkNat x y =
  case (someNatVal x, someNatVal y) of
    (Just (SomeNat px), Just (SomeNat py)) ->
      case sameNat px py of
        Just Refl -> True
        Nothing -> False
    _ -> False

checkSym :: String -> String -> Bool
checkSym a b =
  case (someSymbolVal a, someSymbolVal b) of
    (SomeSymbol pa, SomeSymbol pb) ->
      case sameSymbol pa pb of
        Just Refl -> True
        Nothing -> False

main :: IO ()
main = do
  let xs = cInsert (3 :: Int) (cInsert 1 cEmpty) :: [Int]
  print (cToList xs)
  let v1 :: If (IsInt Int) Int String
      v1 = 42
      v2 :: If (IsInt Bool) Int String
      v2 = "not-int"
  print (v1, v2)
  print (injectiveUse (Just (1 :: Int)) 77, injectiveUse (Right True :: Either String Bool) False)
  print (natVal (Proxy @(3 + 4 * 5)), symbolVal (Proxy @"hello"))
  print (checkNat 10 10, checkNat 10 11, checkSym "abc" "abc", checkSym "abc" "xyz")
