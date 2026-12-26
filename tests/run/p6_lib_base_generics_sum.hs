{-# LANGUAGE DeriveGeneric, TypeOperators, FlexibleContexts #-}
module Main where
import GHC.Generics

data Shape = Dot | Line Int | Rect Int Int deriving (Show, Eq, Generic)

class GTag f where
  gtag :: f p -> Int
  gsize :: f p -> Int

instance GTag U1 where gtag U1 = 0; gsize U1 = 1
instance GTag (K1 i c) where gtag _ = 0; gsize _ = 1
instance GTag f => GTag (M1 i t f) where
  gtag (M1 x) = gtag x
  gsize (M1 x) = gsize x
instance (GTag a, GTag b) => GTag (a :*: b) where
  gtag _ = 0
  gsize _ = 1
instance (GTag a, GTag b) => GTag (a :+: b) where
  gtag (L1 a) = gtag a
  gtag (R1 b) = gsize (undefined :: a p) + gtag b
  gsize _ = gsize (undefined :: a p) + gsize (undefined :: b p)

conTag :: (Generic a, GTag (Rep a)) => a -> Int
conTag = gtag . from

main :: IO ()
main = do
  let xs = [Dot, Line 5, Rect 3 4]
  print (map conTag xs)
  print (map (\s -> to (from s) == s) xs)
