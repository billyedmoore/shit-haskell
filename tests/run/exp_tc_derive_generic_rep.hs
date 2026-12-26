{-# LANGUAGE DeriveGeneric, FlexibleContexts, FlexibleInstances, TypeOperators #-}
module Main where
import GHC.Generics

class GSum f where
  gsum :: f p -> Int

instance GSum U1 where
  gsum U1 = 0

instance GSum (K1 i Int) where
  gsum (K1 n) = n

instance (GSum a, GSum b) => GSum (a :*: b) where
  gsum (x :*: y) = gsum x + gsum y

instance (GSum a, GSum b) => GSum (a :+: b) where
  gsum (L1 x) = gsum x
  gsum (R1 y) = gsum y

instance GSum a => GSum (M1 i c a) where
  gsum (M1 x) = gsum x

data Shape = Dot Int | Rect Int Int | Tri Int Int Int
  deriving (Eq, Show, Generic)

sumFields :: (Generic a, GSum (Rep a)) => a -> Int
sumFields = gsum . from

main :: IO ()
main = do
  let s = Rect 3 7
  print (sumFields (Dot 5), sumFields s, sumFields (Tri 1 2 3))
  print ((to (from s) :: Shape) == s)
