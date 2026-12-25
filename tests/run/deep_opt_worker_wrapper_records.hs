{-# LANGUAGE BangPatterns #-}
module Main where

import Data.Word (Word64)

data Vec2 = Vec2
  { vx :: {-# UNPACK #-} !Double
  , vy :: {-# UNPACK #-} !Double
  } deriving (Eq, Show)

data Particle = Particle
  { pId   :: {-# UNPACK #-} !Int
  , pHash :: {-# UNPACK #-} !Word64
  , pPos  :: {-# UNPACK #-} !Vec2
  , pVel  :: {-# UNPACK #-} !Vec2
  } deriving (Eq, Show)

{-# NOINLINE stepParticle #-}
stepParticle :: Double -> Double -> Int -> Particle -> Particle
stepParticle !dt !damp = go
  where
    go 0 !p = p
    go !n (Particle pid h (Vec2 x y) (Vec2 dx dy)) =
      let !x'  = x + dx * dt
          !y'  = y + dy * dt
          !dx' = dx * damp
          !dy' = dy * damp
          !h'  = h * 6364136223846793005 + fromIntegral (pid + n)
      in go (n - 1) (Particle pid h' (Vec2 x' y') (Vec2 dx' dy'))

{-# NOINLINE sumRecords #-}
sumRecords :: Int -> Int -> (Int, Word64)
sumRecords !bias !limit = go 1 0 1
  where
    go !i !accInt !accW
      | i > limit = (accInt, accW)
      | otherwise = go (i + 1) (accInt + i + bias) (accW + fromIntegral (i * i))

round4 :: Double -> Int
round4 d = round (d * 10000)

main :: IO ()
main = do
  let p0 = Particle 7 12345 (Vec2 1.0 (-2.0)) (Vec2 0.5 0.25)
      p1 = stepParticle 0.5 0.5 10 p0
      Vec2 rx ry = pPos p1
      Vec2 rvx rvy = pVel p1
  print (pId p1, pHash p1)
  print (round4 rx, round4 ry, round4 rvx, round4 rvy)
  print (sumRecords 3 500)
