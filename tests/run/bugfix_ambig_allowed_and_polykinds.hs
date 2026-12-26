{-# LANGUAGE AllowAmbiguousTypes, DataKinds, PolyKinds, ScopedTypeVariables, TypeApplications, TypeFamilyDependencies #-}
module Main where
import Data.Proxy (Proxy(..))
import Data.Typeable (Typeable, typeRep)

typeName :: forall a. Typeable a => String
typeName = show (typeRep (Proxy :: Proxy a))

type family Inj a = r | r -> a
type instance Inj Int = Bool
type instance Inj Char = String

fromInj :: Inj a ~ b => a -> b -> (a, b)
fromInj x y = (x, y)

polyId :: forall k (a :: k). Proxy a -> Proxy a
polyId p = p

main :: IO ()
main = do
  putStrLn (typeName @Int)
  putStrLn (typeName @(Maybe Char))
  print (fromInj (1 :: Int) True)
  print (polyId (Proxy :: Proxy 'True) == Proxy)
