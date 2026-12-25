{-# LANGUAGE DataKinds, TypeApplications, ScopedTypeVariables, GADTs, KindSignatures, TypeOperators, AllowAmbiguousTypes #-}
module Main where

import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import GHC.TypeLits

data Tagged (s :: Symbol) (n :: Nat) a = Tagged a

showTagged :: forall s n a. (KnownSymbol s, KnownNat n, Show a) => Tagged s n a -> String
showTagged (Tagged x) = symbolVal (Proxy @s) ++ "#" ++ show (natVal (Proxy @n)) ++ "=" ++ show x

describeNat :: Integer -> String
describeNat k = case someNatVal k of
  Nothing -> "invalid:" ++ show k
  Just (SomeNat (p :: Proxy n)) ->
    let eqCheck = case sameNat p (Proxy @42) of
          Just Refl -> "is42"
          Nothing   -> "not42"
        ordCheck = case cmpNat p (Proxy @10) of
          LTI -> "<10"
          EQI -> "==10"
          GTI -> ">10"
     in show (natVal p) ++ ":" ++ eqCheck ++ ":" ++ ordCheck

describeSym :: String -> String
describeSym s = case someSymbolVal s of
  SomeSymbol (p :: Proxy sym) ->
    let eqCheck = case sameSymbol p (Proxy @"alpha") of
          Just Refl -> "isAlpha"
          Nothing   -> "other"
        ordCheck = case cmpSymbol p (Proxy @"mid") of
          LTI -> "<mid"
          EQI -> "==mid"
          GTI -> ">mid"
     in symbolVal p ++ ":" ++ eqCheck ++ ":" ++ ordCheck

main :: IO ()
main = do
  putStrLn (showTagged (Tagged True :: Tagged "flag" 3 Bool))
  putStrLn (showTagged (Tagged (99 :: Int) :: Tagged "count" 128 Int))
  mapM_ (putStrLn . describeNat) [-1, 0, 10, 42]
  mapM_ (putStrLn . describeSym) ["alpha", "mid", "zeta"]
