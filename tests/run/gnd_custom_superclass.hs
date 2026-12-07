{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- GeneralizedNewtypeDeriving and DerivingVia must reconstruct superclass dictionaries
-- from the derived type's own instances rather than reusing the representation's dict.
module Main where

newtype Noose = MkNoose ()
  deriving (Ord)

instance Eq Noose where
  _ == _ = False

eqViaOrd :: Ord a => a -> a -> Bool
eqViaOrd x y = x == y

class Base a where
  baseVal :: a -> Int

class Base a => Sub a where
  subVal :: a -> Int

instance Base Int where
  baseVal x = x

instance Sub Int where
  subVal x = x + 10

newtype ViaInt = ViaInt Int
  deriving (Sub) via Int

instance Base ViaInt where
  baseVal (ViaInt x) = x * 100

baseViaSub :: Sub a => a -> Int
baseViaSub = baseVal

main :: IO ()
main = do
  print (MkNoose () == MkNoose ())
  print (eqViaOrd (MkNoose ()) (MkNoose ()))
  print (compare (MkNoose ()) (MkNoose ()))
  print (subVal (ViaInt 3))
  print (baseViaSub (ViaInt 3))
