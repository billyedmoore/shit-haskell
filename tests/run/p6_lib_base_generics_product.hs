{-# LANGUAGE DeriveGeneric, TypeOperators, FlexibleContexts #-}
module Main where
import GHC.Generics

data Pt = Pt Int Double Bool deriving (Show, Eq, Generic)

class GCount f where
  gcount :: f p -> Int

instance GCount U1 where gcount U1 = 0
instance GCount (K1 i c) where gcount _ = 1
instance GCount f => GCount (M1 i t f) where gcount (M1 x) = gcount x
instance (GCount a, GCount b) => GCount (a :*: b) where
  gcount (a :*: b) = gcount a + gcount b

countFields :: (Generic a, GCount (Rep a)) => a -> Int
countFields = gcount . from

main :: IO ()
main = do
  let p = Pt 7 2.5 True
  print (to (from p) == p)
  print (countFields p)
