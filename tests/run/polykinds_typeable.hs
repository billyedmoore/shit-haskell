{-# LANGUAGE PolyKinds, DataKinds, GADTs, PatternSynonyms, KindSignatures,
             StandaloneKindSignatures, TypeApplications, TypeOperators,
             ScopedTypeVariables #-}
-- Typeable representations for poly-kinded type constructors, promoted data
-- constructors, polymorphic kind extraction, and Data.Binary round-trips.
module Main where

import Data.Binary (decode, encode)
import Data.Functor.Compose (Compose)
import Data.Functor.Const (Const)
import Data.Functor.Product (Product)
import Data.Functor.Sum (Sum)
import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:), (:~~:))
import Type.Reflection
import Type.Reflection.Unsafe (tyConKindArgs)

data MyProxy a = MyProxy
data MyApp f a = MyApp (f a)
data TwoKind (a :: k1) (b :: k2) = TwoKind

polyProxy :: forall k (a :: k). (Typeable k, Typeable a) => Proxy a -> TypeRep (Proxy a)
polyProxy _ = typeRep

polyApp :: forall k1 k2 (f :: k1 -> k2) (a :: k1). (Typeable k1, Typeable k2, Typeable f, Typeable a) => Proxy f -> Proxy a -> TypeRep (TwoKind f a)
polyApp _ _ = typeRep

checkRep :: forall k (a :: k). TypeRep a -> IO ()
checkRep r = do
  let sr = SomeTypeRep r
      rt = decode (encode sr) :: SomeTypeRep
  putStrLn (show r ++ " | kind=" ++ show (typeRepKind r)
            ++ " | nkv=" ++ show (tyConKindArgs (typeRepTyCon r))
            ++ " | rt=" ++ show (rt == sr))

main :: IO ()
main = do
  checkRep (typeRep @Int)
  checkRep (typeRep @Type)
  checkRep (typeRep @(Proxy Int))
  checkRep (typeRep @(Proxy Maybe))
  checkRep (typeRep @(Proxy Either))
  checkRep (typeRep @(Proxy 'True))
  checkRep (typeRep @(Proxy ('Just 'True)))
  checkRep (typeRep @(Proxy '[Int, Bool]))
  checkRep (typeRep @(Proxy 42))
  checkRep (typeRep @(Proxy "hi"))
  checkRep (typeRep @(Proxy Type))
  checkRep (typeRep @(Proxy :: Type -> Type))
  checkRep (typeRep @(Proxy :: Bool -> Type))
  checkRep (typeRep @(Int :~: Int))
  checkRep (typeRep @(Maybe :~: Maybe))
  checkRep (typeRep @(Int :~~: Maybe))
  checkRep (typeRep @(Const Int Bool))
  checkRep (typeRep @(Const Int Maybe))
  checkRep (typeRep @(Compose Maybe [] Int))
  checkRep (typeRep @(Sum Maybe [] Int))
  checkRep (typeRep @(Product Maybe [] Int))
  checkRep (typeRep @('Just 'True))
  checkRep (typeRep @('Nothing :: Maybe Int))
  checkRep (typeRep @('[] :: [Int]))
  checkRep (typeRep @('[Int, Bool]))
  checkRep (typeRep @('(Int, Bool)))
  checkRep (typeRep @(MyProxy Maybe))
  checkRep (typeRep @(MyApp Maybe Int))
  checkRep (typeRep @(TwoKind Maybe 'True))
  -- Polymorphic kind extraction at runtime
  checkRep (polyProxy (Proxy :: Proxy Int))
  checkRep (polyProxy (Proxy :: Proxy Maybe))
  checkRep (polyProxy (Proxy :: Proxy 'True))
  checkRep (polyProxy (Proxy :: Proxy ('Just 'True)))
  checkRep (polyProxy (Proxy :: Proxy 7))
  checkRep (polyApp (Proxy :: Proxy Maybe) (Proxy :: Proxy Int))
  checkRep (polyApp (Proxy :: Proxy Either) (Proxy :: Proxy Bool))
  -- Distinct kind instantiations have distinct fingerprints
  print (SomeTypeRep (typeRep @(Proxy :: Type -> Type)) == SomeTypeRep (typeRep @(Proxy :: Bool -> Type)))
  print (SomeTypeRep (typeRep @(Proxy :: Type -> Type)) == SomeTypeRep (typeRep @(Proxy :: Type -> Type)))
  inspectApp (typeRep @(Proxy Maybe))

inspectApp :: forall k (a :: k). TypeRep a -> IO ()
inspectApp r = case r of
  App (Con' tc ks) x ->
    putStrLn ("Con' tc=" ++ show tc ++ " nkv=" ++ show (tyConKindArgs tc) ++ " ks=" ++ show ks ++ " x=" ++ show x)
  _ -> putStrLn "unexpected"
