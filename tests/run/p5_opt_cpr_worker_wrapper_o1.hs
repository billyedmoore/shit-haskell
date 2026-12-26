{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Exception (ErrorCall(..), try, evaluate)

data Stats = Stats {-# UNPACK #-} !Int {-# UNPACK #-} !Double {-# UNPACK #-} !Word
  deriving (Show, Eq)

newtype Wrap = Wrap (Int, Int) deriving (Show, Eq)

{-# NOINLINE accumStats #-}
accumStats :: Int -> Stats -> Stats
accumStats 0 st = st
accumStats n (Stats s d w)
  | n < 0     = error "negative-count"
  | otherwise = accumStats (n - 1) (Stats (s + n) (d + fromIntegral n * 0.5) (w + fromIntegral (n * n)))

{-# NOINLINE divPair #-}
divPair :: Int -> Int -> Wrap
divPair a b
  | b == 0    = error "zero-divisor"
  | otherwise = Wrap (a `quot` b, a `rem` b)

{-# NOINLINE nestedCPR #-}
nestedCPR :: Int -> (Int, (Double, Word))
nestedCPR n =
  let go !k !s !d !w
        | k <= 0    = (s, (d, w))
        | otherwise = go (k - 1) (s + k * 3) (d + 0.25) (w + fromIntegral k)
  in go n 0 0.0 0

main :: IO ()
main = do
  print (accumStats 50 (Stats 0 0.0 0))
  print (divPair 12345 67)
  print (nestedCPR 40)
  e1 <- try (evaluate (accumStats (-1) (Stats 0 0 0))) :: IO (Either ErrorCall Stats)
  e2 <- try (evaluate (divPair 10 0)) :: IO (Either ErrorCall Wrap)
  print (either (\(ErrorCall m) -> takeWhile (/= '\n') m) show e1)
  print (either (\(ErrorCall m) -> takeWhile (/= '\n') m) show e2)
