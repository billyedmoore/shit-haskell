-- Iterative radix-2 Cooley-Tukey FFT on unboxed Double arrays: floating-point arithmetic,
-- bit-reversal permutation, and mutable STUArray inner loops.
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newArray, readArray, writeArray)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))

bitRev :: Int -> Int -> Int
bitRev !bits !x = go bits x 0
  where
    go 0 _ !acc = acc
    go !b !v !acc = go (b - 1) (v `shiftR` 1) ((acc `shiftL` 1) .|. (v .&. 1))

fftInPlace :: Bool -> Int -> Int -> STUArray s Int Double -> STUArray s Int Double -> ST s ()
fftInPlace inv !n !logN re im = do
  let permute !i
        | i >= n = pure ()
        | otherwise = do
            let !j = bitRev logN i
            if i < j
              then do
                ri <- readArray re i; rj <- readArray re j
                ii <- readArray im i; ij <- readArray im j
                writeArray re i rj; writeArray re j ri
                writeArray im i ij; writeArray im j ii
              else pure ()
            permute (i + 1)
  permute 0
  let sign = if inv then 1.0 else -1.0
      stages !len
        | len > n = pure ()
        | otherwise = do
            let !half = len `shiftR` 1
                !ang = sign * (2.0 * pi / fromIntegral len)
                !wlenR = cos ang
                !wlenI = sin ang
                blocks !i
                  | i >= n = pure ()
                  | otherwise = do
                      let butterfly !j !wr !wi
                            | j >= half = pure ()
                            | otherwise = do
                                let !idx1 = i + j
                                    !idx2 = idx1 + half
                                uR <- readArray re idx1
                                uI <- readArray im idx1
                                vR0 <- readArray re idx2
                                vI0 <- readArray im idx2
                                let !vR = vR0 * wr - vI0 * wi
                                    !vI = vR0 * wi + vI0 * wr
                                writeArray re idx1 (uR + vR)
                                writeArray im idx1 (uI + vI)
                                writeArray re idx2 (uR - vR)
                                writeArray im idx2 (uI - vI)
                                let !wr' = wr * wlenR - wi * wlenI
                                    !wi' = wr * wlenI + wi * wlenR
                                butterfly (j + 1) wr' wi'
                      butterfly 0 1.0 0.0
                      blocks (i + len)
            blocks 0
            stages (len `shiftL` 1)
  stages 2
  if inv
    then do
      let !invN = 1.0 / fromIntegral n
          scale !i
            | i >= n = pure ()
            | otherwise = do
                r <- readArray re i; imv <- readArray im i
                writeArray re i (r * invN)
                writeArray im i (imv * invN)
                scale (i + 1)
      scale 0
    else pure ()

runFFT :: Int -> Int -> Int -> Int
runFFT !logN !iters !seed = runST $ do
  let !n = 1 `shiftL` logN
  re <- newArray (0, n - 1) 0.0 :: ST s (STUArray s Int Double)
  im <- newArray (0, n - 1) 0.0 :: ST s (STUArray s Int Double)
  let initArr !i
        | i >= n = pure ()
        | otherwise = do
            let !x = fromIntegral ((i * 17 + seed) `mod` 1024) / 512.0 - 1.0
                !y = fromIntegral ((i * 31 + seed * 3) `mod` 1024) / 512.0 - 1.0
            writeArray re i x
            writeArray im i y
            initArr (i + 1)
  initArr 0
  let loop 0 = pure ()
      loop !k = do
        fftInPlace False n logN re im
        fftInPlace True n logN re im
        loop (k - 1)
  loop iters
  let checksum !i !acc
        | i >= n = pure acc
        | otherwise = do
            r <- readArray re i
            imv <- readArray im i
            let !q = round ((r + imv) * 1000.0) :: Int
            checksum (i + 1) (acc + q)
  checksum 0 0

main :: IO ()
main = print (runFFT 13 16 7)
