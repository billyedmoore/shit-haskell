{-# LANGUAGE DataKinds, PolyKinds, TypeFamilies #-}
module Main where
import Data.Proxy (Proxy(..))

type family Same (a :: k) (b :: k) :: Bool where
  Same a a = 'True
  Same a b = 'False

class ReifyBool (b :: Bool) where
  reifyBool :: Proxy b -> Bool
instance ReifyBool 'True where
  reifyBool _ = True
instance ReifyBool 'False where
  reifyBool _ = False

main :: IO ()
main = do
  print (reifyBool (Proxy :: Proxy (Same Int Int)))
  print (reifyBool (Proxy :: Proxy (Same Int Bool)))
  print (reifyBool (Proxy :: Proxy (Same (Maybe Int) (Maybe Int))))
  print (reifyBool (Proxy :: Proxy (Same (Maybe Int) (Maybe Char))))
