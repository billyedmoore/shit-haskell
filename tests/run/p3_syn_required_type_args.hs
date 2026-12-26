{-# LANGUAGE DataKinds, ExplicitNamespaces, PolyKinds, RankNTypes, RequiredTypeArguments, ScopedTypeVariables, TypeApplications #-}
module Main where
import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import Data.Typeable (Typeable, typeRep)

-- Visible forall `forall a ->` in top-level function.
showTy :: forall a -> Typeable a => String
showTy t = show (typeRep (Proxy @t))

-- Visible forall in a class method.
class Describe (k :: Type) where
  describe :: forall a -> (a ~ k, Typeable a) => String

instance Describe Int where
  describe t = "Int:" ++ show (typeRep (Proxy @t))

-- Visible forall in a type synonym + higher-rank callback accepting visible forall.
type TyNamer = forall (a :: Type) -> Typeable a => String

callNamer :: TyNamer -> (String, String)
callNamer f = (f Int, f (Maybe Bool))

-- Lambda with visible type binder.
pairTy :: forall a -> forall b -> (Typeable a, Typeable b) => (String, String)
pairTy = \a b -> (show (typeRep (Proxy @a)), show (typeRep (Proxy @b)))

main :: IO ()
main = do
  putStrLn (showTy Int)
  putStrLn (showTy (Either String (Maybe Int)))
  putStrLn (describe @Int Int)
  print (callNamer showTy)
  print (pairTy Bool Char)
