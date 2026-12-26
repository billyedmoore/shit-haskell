module Main where

data Box = Box {-# UNPACK #-} !Int {-# NOUNPACK #-} !Int
  deriving (Eq, Show)

{-# INLINE alwaysInline #-}
alwaysInline :: Int -> Int
alwaysInline x = x * 2 + 1

{-# INLINE [1] phasedInline #-}
phasedInline :: Int -> Int
phasedInline x = x + 10

{-# NOINLINE neverInline #-}
neverInline :: Int -> Int
neverInline x = x * 3

{-# INLINABLE polyAdd #-}
{-# SPECIALIZE polyAdd :: Int -> Int -> Int #-}
{-# SPECIALIZE polyAdd :: Double -> Double -> Double #-}
polyAdd :: Num a => a -> a -> a
polyAdd a b = a + b + a

main :: IO ()
main = do
  let b = Box (alwaysInline 5) (phasedInline (neverInline 4))
      i = polyAdd (7 :: Int) 8
      d = polyAdd (1.5 :: Double) 2.5
  print (b, i, d)
