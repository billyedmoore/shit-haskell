{-# LANGUAGE BangPatterns, MagicHash, ScopedTypeVariables #-}
module Main where

-- Covers -O2 with SPECIALIZE, RULES (phased), INLINE, NOINLINE, INLINABLE,
-- UNPACK, NOUNPACK, SCC expressions, and worker-wrapper on unpacked records.

data Vec3 = Vec3 {-# UNPACK #-} !Int {-# UNPACK #-} !Int {-# NOUNPACK #-} !Int
  deriving (Eq, Show)

{-# INLINE [1] addVec #-}
addVec :: Vec3 -> Vec3 -> Vec3
addVec (Vec3 x1 y1 z1) (Vec3 x2 y2 z2) = Vec3 (x1 + x2) (y1 + y2) (z1 + z2)

{-# NOINLINE [1] scaleVec #-}
scaleVec :: Int -> Vec3 -> Vec3
scaleVec !k (Vec3 x y z) = Vec3 (k * x) (k * y) (k * z)

{-# RULES
"scaleVec/scaleVec" [~1] forall a b v. scaleVec a (scaleVec b v) = scaleVec (a * b) v
"scaleVec/1"        [~1] forall v.     scaleVec 1 v = v
  #-}

{-# INLINABLE polyFold #-}
{-# SPECIALIZE polyFold :: (Int -> Int -> Int) -> Int -> [Int] -> Int #-}
{-# SPECIALIZE polyFold :: (Double -> Double -> Double) -> Double -> [Double] -> Double #-}
polyFold :: Num a => (a -> a -> a) -> a -> [a] -> a
polyFold f = go
  where
    go !acc []     = acc
    go !acc (x:xs) = go (f acc x) xs

{-# NOINLINE opaqueDouble #-}
opaqueDouble :: Int -> Int
opaqueDouble x = {-# SCC "opaque_double" #-} (x + x)

sumVecs :: Int -> Vec3
sumVecs n = go n (Vec3 0 0 0)
  where
    go 0 !acc = acc
    go !k !acc =
      let v = scaleVec 2 (scaleVec 3 (Vec3 k (k + 1) (k + 2)))
      in go (k - 1) (addVec acc v)

main :: IO ()
main = do
  let v1 = sumVecs 100
      v2 = scaleVec 1 v1
      s1 = polyFold (+) (0 :: Int) [1..50]
      s2 = polyFold (+) (0.0 :: Double) [0.5, 1.5, 2.5, 3.5]
      s3 = {-# SCC "main_calc" #-} opaqueDouble 21
  print v1
  print (v1 == v2)
  print s1
  print s2
  print s3
