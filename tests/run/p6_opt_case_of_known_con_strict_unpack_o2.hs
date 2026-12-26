module Main where

data Vec3 = Vec3 {-# UNPACK #-} !Int {-# UNPACK #-} !Double {-# UNPACK #-} !Int deriving Show

addV :: Vec3 -> Vec3 -> Vec3
addV (Vec3 a b c) (Vec3 d e f) = Vec3 (a + d) (b + e) (c + f)

step :: Int -> Vec3 -> Vec3
step 0 v = v
step n v = step (n - 1) (addV v (Vec3 n (fromIntegral n * 0.5) (n * 2)))

main :: IO ()
main = print (step 100 (Vec3 0 0.0 0))
