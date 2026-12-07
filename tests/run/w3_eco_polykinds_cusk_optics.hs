{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
module Main where

import Data.Proxy (Proxy(..))

-- Minimized optics-core repro:
-- CUSK on closed type family enables polymorphic kind recursion `Defined (f _) = Defined f`.
type family Defined (f :: k) :: Bool where
  Defined (f _) = Defined f
  Defined _     = 'True

class ReflectBool (b :: Bool) where
  reflectBool :: Proxy b -> Bool

instance ReflectBool 'True where
  reflectBool _ = True

instance ReflectBool 'False where
  reflectBool _ = False

main :: IO ()
main = do
  print (reflectBool (Proxy :: Proxy (Defined Int)))
  print (reflectBool (Proxy :: Proxy (Defined (Maybe Int))))
  print (reflectBool (Proxy :: Proxy (Defined (Either Int Bool))))
