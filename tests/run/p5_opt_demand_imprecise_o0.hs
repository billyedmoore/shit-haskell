{-# LANGUAGE BangPatterns, UnboxedTuples #-}
module Main where

import Control.Exception (ErrorCall(..), try, evaluate)
import GHC.Conc (pseq)

data Box = Box { bStrict :: !Int, bLazy :: Int }

{-# NOINLINE pickBranch #-}
pickBranch :: Bool -> Int -> Int -> Int
pickBranch True  x _ = x + 1
pickBranch False _ y = y + 2

{-# NOINLINE forcePseq #-}
forcePseq :: Int -> Int -> Int
forcePseq x y = x `pseq` (y + 1)

{-# NOINLINE forceSeq #-}
forceSeq :: Int -> Int -> Int
forceSeq x y = x `seq` (y + 1)

{-# NOINLINE mkStrictOnly #-}
mkStrictOnly :: Int -> Int -> Int
mkStrictOnly a b = bStrict (Box a b)

catchErr :: a -> IO String
catchErr v = do
  r <- try (evaluate v)
  case r of
    Left (ErrorCall msg) -> pure ("ERR:" ++ takeWhile (/= '\n') msg)
    Right _              -> pure "OK"

main :: IO ()
main = do
  print (pickBranch True 10 (error "boom-lazy-1"))
  print (pickBranch False (error "boom-lazy-2") 20)
  print (mkStrictOnly 42 (error "boom-lazy-field"))
  e1 <- catchErr (mkStrictOnly (error "boom-strict-field") 99)
  e2 <- catchErr (forcePseq (error "pseq-first") (error "pseq-second"))
  e3 <- catchErr (forcePseq 1 (error "pseq-second-only"))
  e4 <- catchErr (forceSeq (error "seq-first") 5)
  e5 <- catchErr (let !x = error "bang-forced" in const (7 :: Int) x)
  putStrLn e1
  putStrLn e2
  putStrLn e3
  putStrLn e4
  putStrLn e5
