#!/usr/bin/env python3
"""5-Way Differential Fuzzer for hsc vs GHC.

Generates randomized valid Haskell programs stressing tricky semantics:
  1. patterns    - nested ADTs, guards, PatternGuards, ViewPatterns, irrefutable ~,
                   bang !, MultiWayIf, LambdaCase, records (out-of-order), overlapping
                   and duplicate literal patterns (core/matcher.rs).
  2. strictness  - seq, pseq, evaluate, infinite lists/knots, mutual recursion,
                   polymorphic let/where, strictness order probes, newtype vs data.
  3. numerics    - Int/Int8..64, Word/Word8..64, Integer (BigInt multi-limb div/rem/
                   divMod/shift/bitwise/pow/gcd/toDouble in crates/hsc-rts/src/bigint.rs),
                   Float/Double (NaN, -0.0, Inf, subnormals, encodeFloat/decodeFloat).
  4. concurrency - deterministic forkIO, MVar (readers/takers/putters/try*),
                   STM/TVar/retry/orElse/catchSTM, mask/uninterruptibleMask/throwTo,
                   bracket/catch/try/evaluate/SomeException hierarchy (conc/sched).
  5. unboxed_mem - UnboxedTuples, UnboxedSums, IORef, STRef, ByteArray#/MutableByteArray#.

Each generated program is compared 5 ways:
  - ghc -O2 (oracle)
  - hsc --run [-dcore-lint] (interpreter)
  - hsc --native -O0 [-dcore-lint]
  - hsc --native -O1 [-dcore-lint]
  - hsc --native -O2 [-dcore-lint]

Usage:
  python3 tools/fuzz_diff.py --hsc target/release/hsc --count 550 --workers 12 --out /tmp/fuzz_out
"""

from __future__ import annotations

import argparse
import concurrent.futures
import dataclasses
import json
import os
import random
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path
from typing import Dict, List, Optional, Tuple


# ---------------------------------------------------------------------------
# Helpers for randomized Haskell generation
# ---------------------------------------------------------------------------

def hs_int(x: int) -> str:
    return f"({x})" if x < 0 else str(x)


def hs_char(c: str) -> str:
    return "'" + c.replace("\\", "\\\\").replace("'", "\\'") + "'"


# ---------------------------------------------------------------------------
# Family 1: Patterns (core/matcher.rs stress)
# ---------------------------------------------------------------------------

def gen_patterns(rng: random.Random, idx: int) -> str:
    variant = idx % 6
    seed_vals = [rng.randint(-12, 12) for _ in range(10)]
    c1, c2, c3, c4 = rng.sample(list("abcdefghxyz01239"), 4)
    k1, k2, k3 = rng.sample(range(-5, 10), 3)
    b1, b2, b3 = rng.randint(1, 7), rng.randint(1, 7), rng.randint(1, 7)

    if variant == 0:
        # Overlapping constructors, out-of-order records, guards with let & where, fallthrough
        return f"""{{-# LANGUAGE PatternGuards, BangPatterns, ViewPatterns, MultiWayIf, LambdaCase, ScopedTypeVariables #-}}
module Main where
import Control.Exception (SomeException, evaluate, try)

data Rec = Rec {{ rA :: Int, rB :: Bool, rC :: Maybe Int, rD :: Char }}
  deriving (Show, Eq)

data Tree = Leaf Int | Node !Int Tree Tree | Tagged Rec Tree
  deriving (Show, Eq)

viewPair :: Int -> (Int, Int)
viewPair x = (x `mod` {b1 + 1}, x `div` {b2 + 1})

matchRec :: Rec -> Int
matchRec Rec{{ rD = {hs_char(c1)}, rA = a, rC = Just c }}
  | let s = a + c
  , s > {hs_int(k1)} = s * 2 + w
  | Just d <- Just (a - c)
  , d < {hs_int(k2)} = d + w
  where w = a * {b3} + {hs_int(k3)}
matchRec Rec{{ rC = ~(Just x), rB = True, rA = a }}
  | a > {hs_int(k2)} = a + {b1}
  | otherwise = a - {b2}
matchRec Rec{{ rD = {hs_char(c2)}, rB = False, rA = !a }} = a * 3 + {b1}
matchRec r@Rec{{ rA = (viewPair -> (p, q)), rD = d }}
  | p == 0 = q + fromEnum d + rA r
  | p == 1, let z = q * 2 = z - rA r
  | otherwise = p + q + w
  where w = if rB r then {b1} else {b2}

matchTree :: Tree -> Int
matchTree = \\case
  Leaf {hs_int(k1)} -> {b1 * 10}
  Leaf {hs_int(k2)} -> {b2 * 10}
  Leaf {hs_int(k1)} -> 99999  -- duplicate literal, must be shadowed
  Leaf n
    | n < 0 -> negate n + {b3}
    | otherwise -> n * 2
  Node 0 (Leaf a) ~(Leaf b) -> a + {b1}
  Node !k l@(Leaf x) r -> k + x + matchTree r
  Node k (Node k2 l1 r1) r2
    | k + k2 > {hs_int(k3)} -> matchTree l1 + matchTree r1 + matchTree r2
    | otherwise -> k - k2 + matchTree r2
  Tagged rec t -> matchRec rec + matchTree t

safeEval :: forall a. a -> IO String
safeEval x = do
  r <- try (evaluate x) :: IO (Either SomeException a)
  pure $ case r of
    Left _ -> "ERR"
    Right _ -> "OK"

main :: IO ()
main = do
  let recs =
        [ Rec {hs_int(seed_vals[0])} True (Just {hs_int(seed_vals[1])}) {hs_char(c1)}
        , Rec {hs_int(seed_vals[2])} True Nothing {hs_char(c1)}
        , Rec {hs_int(seed_vals[3])} False (Just {hs_int(seed_vals[4])}) {hs_char(c2)}
        , Rec {hs_int(seed_vals[5])} True (Just {hs_int(seed_vals[6])}) {hs_char(c3)}
        , Rec {hs_int(seed_vals[7])} False Nothing {hs_char(c4)}
        ]
  print (map matchRec recs)
  let ts =
        [ Leaf {hs_int(k1)}, Leaf {hs_int(k2)}, Leaf {hs_int(seed_vals[8])}
        , Node 0 (Leaf {hs_int(seed_vals[0])}) (error "lazy-leaf")
        , Node {hs_int(b1)} (Leaf {hs_int(b2)}) (Leaf {hs_int(b3)})
        , Node {hs_int(seed_vals[1])} (Node {hs_int(seed_vals[2])} (Leaf 1) (Leaf 2)) (Leaf 3)
        , Tagged (head recs) (Leaf {hs_int(seed_vals[9])})
        ]
  print (map matchTree ts)
  -- Verify strict field in Node and bang pattern force bottom
  putStrLn =<< safeEval (matchTree (Node (error "strict-node") (Leaf 1) (Leaf 2)))
  putStrLn =<< safeEval (matchRec (Rec (error "bang-a") False Nothing {hs_char(c2)}))
  -- Verify lazy pattern does NOT force Nothing when x unused
  putStrLn =<< safeEval (matchRec (Rec {hs_int(k2 + 5)} True Nothing {hs_char(c3)}))
"""

    elif variant == 1:
        # Irrefutable ~ patterns: nested, with ! inside, with @ as-patterns, with ViewPatterns
        return f"""{{-# LANGUAGE BangPatterns, ViewPatterns, PatternGuards, ScopedTypeVariables #-}}
module Main where
import Control.Exception (SomeException, evaluate, try)

data Box a = Empty | Box a a deriving (Show, Eq)

fLazyUnused :: (Int, (Int, Int)) -> Int
fLazyUnused ~(a, ~(b, c)) = {hs_int(seed_vals[0])}

fLazyPartial :: (Int, (Int, Int)) -> Int
fLazyPartial ~(a, ~(b, c)) = a + {hs_int(b1)}

fLazyBangUnused :: (Int, Int) -> Int
fLazyBangUnused ~(!a, b) = {hs_int(b2)}

fLazyBangDemanded :: (Int, Int) -> Int
fLazyBangDemanded ~(!a, b) = b + {hs_int(b3)}

fLazyAs :: (Maybe Int, Int) -> (Bool, Int)
fLazyAs ~(x@(Just y), z) = (z > 0, if z > 0 then y + {hs_int(b1)} else length (show x))

fLazyView :: (Int -> (Int, Int)) -> (Int, Int) -> Int -> Int
fLazyView _ ~(a, b) flag = if flag > 0 then a + b else {hs_int(k1)}

fLazyViewPat :: Int -> Int -> Int
fLazyViewPat flag ~((+ {hs_int(b1)}) -> v) = if flag == 0 then {hs_int(k2)} else v * 2

fLazyConFail :: Box Int -> Int -> Int
fLazyConFail ~(Box x y) flag = if flag == 0 then {hs_int(k3)} else x + y

safe :: forall a. Show a => a -> IO String
safe x = do
  r <- try (let s = show x in length s `seq` pure s) :: IO (Either SomeException String)
  pure $ case r of
    Left _ -> "ERR"
    Right s -> "OK:" ++ s

main :: IO ()
main = do
  putStrLn =<< safe (fLazyUnused (error "top"))
  putStrLn =<< safe (fLazyPartial ({hs_int(seed_vals[1])}, error "inner"))
  putStrLn =<< safe (fLazyBangUnused (error "bang-top"))
  putStrLn =<< safe (fLazyBangUnused (error "bang-fst", {hs_int(seed_vals[2])}))
  -- Demanding b forces the ~(!a, b) pattern match, which forces !a!
  putStrLn =<< safe (fLazyBangDemanded (error "bang-fst", {hs_int(seed_vals[2])}))
  putStrLn =<< safe (fLazyBangDemanded ({hs_int(seed_vals[3])}, {hs_int(seed_vals[4])}))
  putStrLn =<< safe (fLazyAs (Just {hs_int(seed_vals[5])}, 1))
  putStrLn =<< safe (fLazyAs (Nothing, 0))
  putStrLn =<< safe (fLazyAs (Nothing, 1))
  putStrLn =<< safe (fLazyView (\\n -> (n, n + 1)) (error "unused") 0)
  putStrLn =<< safe (fLazyViewPat 0 (error "unused-view"))
  putStrLn =<< safe (fLazyViewPat 1 {hs_int(seed_vals[6])})
  putStrLn =<< safe (fLazyConFail Empty 0)
  putStrLn =<< safe (fLazyConFail Empty 1)
  putStrLn =<< safe (fLazyConFail (Box {hs_int(seed_vals[7])} {hs_int(seed_vals[8])}) 1)
"""

    elif variant == 2:
        # Contiguous & duplicate Int/Char/Int#/Char#/String literal patterns (matcher.rs fast switch!)
        chars = rng.sample(list("abcdefghijklmnopqrstuvwxyz0123456789"), 10)
        ints = rng.sample(range(-20, 40), 10)
        return f"""{{-# LANGUAGE MagicHash, LambdaCase, MultiWayIf #-}}
module Main where
import GHC.Exts

charSwitch :: Char -> Int
charSwitch {hs_char(chars[0])} = {hs_int(seed_vals[0])}
charSwitch {hs_char(chars[1])} = {hs_int(seed_vals[1])}
charSwitch {hs_char(chars[0])} = 77777  -- duplicate, must be ignored
charSwitch {hs_char(chars[2])} = {hs_int(seed_vals[2])}
charSwitch {hs_char(chars[3])} = {hs_int(seed_vals[3])}
charSwitch {hs_char(chars[4])} = {hs_int(seed_vals[4])}
charSwitch {hs_char(chars[2])} = 88888  -- duplicate, must be ignored
charSwitch c = fromEnum c

intSwitch :: Int -> Int
intSwitch {hs_int(ints[0])} = 100
intSwitch {hs_int(ints[1])} = 200
intSwitch {hs_int(ints[2])} = 300
intSwitch {hs_int(ints[1])} = 999  -- duplicate
intSwitch {hs_int(ints[3])} = 400
intSwitch {hs_int(ints[4])} = 500
intSwitch x | x > 0 = x + 1
intSwitch {hs_int(ints[5])} = 600
intSwitch {hs_int(ints[6])} = 700
intSwitch x = x - 1

unboxedSwitch :: Int# -> Int
unboxedSwitch 0# = 10
unboxedSwitch 1# = 20
unboxedSwitch 2# = 30
unboxedSwitch 1# = 999
unboxedSwitch (-1#) = -10
unboxedSwitch x# = I# (x# *# 2#)

unboxedChar :: Char# -> Int
unboxedChar '{chars[0]}'# = 1
unboxedChar '{chars[1]}'# = 2
unboxedChar '{chars[0]}'# = 99
unboxedChar '{chars[2]}'# = 3
unboxedChar c# = I# (ord# c#)

strSwitch :: String -> Int
strSwitch "" = 0
strSwitch "alpha" = 1
strSwitch "beta" = 2
strSwitch "alpha" = 99
strSwitch (c:cs) = fromEnum c + length cs

mwIf :: Int -> Int -> Int
mwIf a b = if
  | a == b -> a * 2
  | let d = a - b, d > {hs_int(b1)} -> d + {hs_int(b2)}
  | Just x <- if a < b then Just (b - a) else Nothing, x > 2 -> x * 3
  | otherwise -> a + b

main :: IO ()
main = do
  print (map charSwitch {json.dumps(''.join(chars))})
  print (map intSwitch {ints!r})
  print [unboxedSwitch i# | (I# i#) <- [-2..4]]
  print [unboxedChar c# | (C# c#) <- {json.dumps(''.join(chars[:6]))}]
  print (map strSwitch ["", "alpha", "beta", "gamma", "a"])
  print [mwIf a b | a <- {seed_vals[:5]!r}, b <- {seed_vals[5:]!r}]
"""

    elif variant == 3:
        # Multi-argument pattern matrices + nested guards + where-clauses + LambdaCase
        return f"""{{-# LANGUAGE LambdaCase, PatternGuards, MultiWayIf, BangPatterns #-}}
module Main where

data E = A Int | B Bool Int | C E E deriving (Show, Eq)

evalPair :: E -> E -> Int
evalPair (A x) (A y)
  | x == y = x * {hs_int(b1)} + helper
  | x > y, let d = x - y, d `mod` 2 == 0 = d + helper
  where helper = x + y + {hs_int(k1)}
evalPair (A x) (B True y) | y > {hs_int(k2)} = x - y
evalPair (A x) (B _ y) = x + y * {hs_int(b2)}
evalPair (B p x) (A y)
  | p, Just z <- if x + y > 0 then Just (x * y) else Nothing = z
  | not p = x - y
evalPair (C l1 r1) (C l2 r2) = evalPair l1 l2 + evalPair r1 r2
evalPair e1 e2 = (\\case
  A n -> n + {hs_int(b3)}
  B t n -> if t then n else -n
  C a b -> evalPair a b) e1 + (\\case
  A n -> n * 2
  B t n -> if t then n + 1 else n - 1
  C a b -> evalPair b a) e2

main :: IO ()
main = do
  let es =
        [ A {hs_int(seed_vals[0])}, A {hs_int(seed_vals[1])}
        , B True {hs_int(seed_vals[2])}, B False {hs_int(seed_vals[3])}
        , C (A {hs_int(seed_vals[4])}) (B True {hs_int(seed_vals[5])})
        , C (B False {hs_int(seed_vals[6])}) (A {hs_int(seed_vals[7])})
        ]
  print [evalPair x y | x <- es, y <- es]
"""

    elif variant == 4:
        # ViewPatterns chains + guards + as-patterns + negative numeric literals
        return f"""{{-# LANGUAGE ViewPatterns, PatternGuards, BangPatterns #-}}
module Main where

classify :: Int -> Either Int (Int, Int)
classify n
  | n < 0 = Left (abs n)
  | otherwise = Right (n `quot` {b1 + 1}, n `rem` {b1 + 1})

step :: Int -> Int
step n = n * {b2} - {hs_int(k1)}

go :: Int -> Int
go x@(classify -> Left a@(step -> s))
  | s > 0 = x + a + s
  | otherwise = x - a - s
go (classify -> Right (q, 0)) = q * 10 + {b3}
go y@(classify -> Right (q, r))
  | q > r, let t = q - r = t + y
  | otherwise = q * r + y

negLit :: Integer -> String
negLit (-100) = "m100"
negLit (-1) = "m1"
negLit 0 = "zero"
negLit 1 = "one"
negLit 100 = "p100"
negLit n = show (n * 2)

main :: IO ()
main = do
  print (map go {seed_vals!r})
  print (map negLit [-100, -50, -1, 0, 1, 50, 100, 100000000000000000000])
"""

    else:
        # Deeply nested pattern guards with shadowing & where-bound recursion
        return f"""{{-# LANGUAGE PatternGuards, BangPatterns, LambdaCase #-}}
module Main where

data ListF = Nil | Cons !Int ListF deriving (Show)

fromList :: [Int] -> ListF
fromList = foldr Cons Nil

score :: ListF -> Int
score xs
  | Cons a (Cons b rest) <- xs
  , let s = a + b
  , s > {hs_int(k1)} = s + rec rest
  | Cons a rest <- xs
  , a `mod` 2 == 0
  , Cons b rest2 <- rest = a * b + rec rest2
  | Cons a rest <- xs = a - rec rest
  | otherwise = {hs_int(b1)}
  where
    rec Nil = 0
    rec (Cons v t) = v + score t

main :: IO ()
main = do
  let ls = map fromList {[seed_vals[i:i+5] for i in range(6)]!r}
  print (map score ls)
"""


# ---------------------------------------------------------------------------
# Family 2: Strictness, laziness, knots, mutual recursion, polymorphic let
# ---------------------------------------------------------------------------

def gen_strictness(rng: random.Random, idx: int) -> str:
    variant = idx % 5
    nums = [rng.randint(-20, 20) for _ in range(10)]
    k1, k2 = rng.randint(2, 6), rng.randint(5, 18)

    if variant == 0:
        # seq, pseq, evaluate, strictness order with distinct error tags
        return f"""{{-# LANGUAGE BangPatterns, ScopedTypeVariables #-}}
module Main where
import Control.Exception (ErrorCall(..), evaluate, try)
import GHC.Conc (pseq)

newtype NT = NT Int deriving (Show)
data DT = DT Int deriving (Show)

matchNT :: NT -> Int
matchNT (NT _) = {hs_int(nums[0])}

matchDT :: DT -> Int
matchDT (DT _) = {hs_int(nums[1])}

errTag :: forall a. a -> IO String
errTag x = do
  r <- try (evaluate x) :: IO (Either ErrorCall a)
  pure $ case r of
    Left (ErrorCall msg) -> "ERR:" ++ takeWhile (/= '\\n') msg
    Right _ -> "OK"

fBang :: Int -> Int -> Int
fBang !a b = b + {hs_int(nums[2])}

fLazy :: Int -> Int -> Int
fLazy a !b = a + {hs_int(nums[3])}

main :: IO ()
main = do
  -- newtype constructor match must be lazy; data constructor match must be strict
  putStrLn =<< errTag (matchNT (error "NT"))
  putStrLn =<< errTag (matchDT (error "DT"))
  -- seq and pseq evaluation order
  putStrLn =<< errTag (error "E1" `seq` error "E2" :: Int)
  putStrLn =<< errTag (error "E1" `pseq` error "E2" :: Int)
  putStrLn =<< errTag (({hs_int(nums[4])} :: Int) `pseq` ({hs_int(nums[5])} :: Int))
  -- bang patterns on arguments
  putStrLn =<< errTag (fBang (error "B1") (error "B2"))
  putStrLn =<< errTag (fLazy (error "L1") (error "L2"))
  putStrLn =<< errTag (let !x = error "LETBANG" in ({hs_int(nums[6])} :: Int))
  putStrLn =<< errTag (let x = error "LETLZY" in ({hs_int(nums[6])} :: Int))
  -- seq inside constructor vs outside
  let p = (error "P1" :: Int, {hs_int(nums[7])} :: Int)
  putStrLn =<< errTag (p `seq` snd p)
  putStrLn =<< errTag (fst p `seq` snd p)
"""

    elif variant == 1:
        # Infinite lists, knots, fix, cyclic structures
        return f"""module Main where
import Data.Function (fix)

data Stream a = S a (Stream a)

takeS :: Int -> Stream a -> [a]
takeS 0 _ = []
takeS n (S x xs) = x : takeS (n - 1) xs

zipWithS :: (a -> b -> c) -> Stream a -> Stream b -> Stream c
zipWithS f (S a as) (S b bs) = S (f a b) (zipWithS f as bs)

fibs :: [Integer]
fibs = {hs_int(abs(nums[0]) + 1)} : {hs_int(abs(nums[1]) + 1)} : zipWith (+) fibs (tail fibs)

cyclicStream :: Stream Int
cyclicStream = s
  where
    s = S {hs_int(nums[2])} (S {hs_int(nums[3])} (zipWithS (\\x y -> (x + y) `mod` 997) s (let S _ t = s in t)))

-- Tie the knot: replace every leaf with the global minimum in a single traversal
data T = L Int | B T T deriving (Show)

repMin :: T -> T
repMin t = t'
  where
    (m, t') = go m t
    go gm (L x) = (x, L gm)
    go gm (B l r) =
      let (ml, l') = go gm l
          (mr, r') = go gm r
      in (min ml mr, B l' r')

factFix :: Integer -> Integer
factFix = fix (\\rec n -> if n <= 1 then 1 else n * rec (n - 1))

main :: IO ()
main = do
  print (take {k2} fibs)
  print (takeS {k2} cyclicStream)
  let tree = B (B (L {hs_int(nums[4])}) (L {hs_int(nums[5])})) (B (L {hs_int(nums[6])}) (L {hs_int(nums[7])}))
  print (repMin tree)
  print (factFix {k1 + 8})
"""

    elif variant == 2:
        # Mutual recursion (3-4 functions) + polymorphic let/where bindings
        return f"""module Main where

mutual :: Int -> (Int, Int, Int)
mutual n = (fA n, fB n, fC n)
  where
    fA k | k <= 0 = {hs_int(nums[0])}
         | otherwise = fB (k - 1) + k
    fB k | k <= 0 = {hs_int(nums[1])}
         | otherwise = fC (k - 1) * 2 - fA (k `div` 2)
    fC k | k <= 0 = {hs_int(nums[2])}
         | otherwise = fA (k - 1) + fB (k `div` 2) + 1

polyLet :: Int -> ((Int, Int), (Bool, Bool), ([Int], [Char]))
polyLet x =
  let dup :: a -> (a, a)
      dup v = (v, v)
      swp :: (a, b) -> (b, a)
      swp (a, b) = (b, a)
      rep :: Int -> a -> [a]
      rep 0 _ = []
      rep n v = v : rep (n - 1) v
  in (dup x, swp (x > 0, x < 5), (rep {k1} x, rep {k1} 'z'))

-- Nested polymorphic where with local mutual recursion
nestedPoly :: [Int] -> (Int, String)
nestedPoly xs = (go id sum xs, go show concat xs)
  where
    go :: (Int -> a) -> ([a] -> b) -> [Int] -> b
    go f g ys = g (evenPart ys)
      where
        evenPart [] = []
        evenPart (z:zs) = f z : oddPart zs
        oddPart [] = []
        oddPart (_:zs) = evenPart zs

main :: IO ()
main = do
  print [mutual i | i <- [-3..10]]
  print (polyLet {hs_int(nums[3])})
  print (nestedPoly {nums!r})
"""

    elif variant == 3:
        # Strict foldl' vs lazy foldr short-circuiting + accumulator thunk stress
        return f"""{{-# LANGUAGE BangPatterns #-}}
module Main where
import Data.List (foldl')

strictSum :: [Int] -> Int
strictSum = go 0
  where
    go !acc [] = acc
    go !acc (x:xs) = go (acc + x * {hs_int(k1)} - {hs_int(nums[0])}) xs

shortFoldr :: [Int] -> Int
shortFoldr = foldr (\\x acc -> if x == {hs_int(nums[1])} then 999 else x + acc) 0

-- Polymorphic recursion (explicit type sig)
data Nest a = Zero a | Succ (Nest (a, a)) deriving (Show)

depth :: Nest a -> Int
depth (Zero _) = 0
depth (Succ n) = 1 + depth n

sumNest :: (a -> Int) -> Nest a -> Int
sumNest f (Zero x) = f x
sumNest f (Succ n) = sumNest (\\(a, b) -> f a + f b) n

main :: IO ()
main = do
  print (strictSum [1..200])
  print (foldl' (\\a b -> a * 3 - b) {hs_int(nums[2])} {nums!r})
  print (shortFoldr ({hs_int(nums[3])} : {hs_int(nums[1])} : error "must-not-force"))
  let n2 :: Nest Int
      n2 = Succ (Succ (Zero (({hs_int(nums[4])}, {hs_int(nums[5])}), ({hs_int(nums[6])}, {hs_int(nums[7])}))))
  print (depth n2, sumNest id n2)
"""

    else:
        # Shadowing, recursive let bindings, CAF sharing vs recomputation, thunk updates
        return f"""{{-# LANGUAGE BangPatterns #-}}
module Main where

cafVal :: [Int]
cafVal = take 20 (iterate (\\x -> (x * 1103515245 + 12345) `mod` 65536) {hs_int(abs(nums[0]) + 7)})

shadowing :: Int -> Int
shadowing x =
  let x1 = x + {hs_int(nums[1])}
  in let x = x1 * 2
     in let y = x + x1
        in case y of
          x -> x + (let x = y - 1 in x)

recTuple :: Int -> (Int, Int)
recTuple n =
  let (a, b) = (if n <= 0 then {hs_int(nums[2])} else fst (recTuple (n - 1)) + n, a * 2 + {hs_int(nums[3])})
  in (a, b)

main :: IO ()
main = do
  print (sum cafVal, last cafVal)
  print (map shadowing {nums!r})
  print [recTuple i | i <- [0..8]]
"""


# ---------------------------------------------------------------------------
# Family 3: Numerics (Int/Word widths, Integer/BigInt, Float/Double)
# ---------------------------------------------------------------------------

def rand_bigint(rng: random.Random) -> int:
    kind = rng.randrange(6)
    if kind == 0:
        return rng.choice([0, 1, -1, 2, -2, 2**31 - 1, -(2**31), 2**32 - 1, 2**32,
                           2**63 - 1, -(2**63), 2**64 - 1, 2**64, -(2**64)])
    elif kind == 1:
        # Power of 2 +/- small offset (hits carry/borrow & Knuth D normalization!)
        p = rng.choice([31, 32, 33, 52, 53, 63, 64, 65, 96, 127, 128, 129, 192, 256])
        off = rng.choice([-2, -1, 0, 1, 2, 2**11 + 1])
        v = (1 << p) + off
        return -v if rng.random() < 0.5 else v
    elif kind == 2:
        # Edge-limb multi-limb integer (0, 1, 0x7fffffff, 0x80000000, 0xfffffffe, 0xffffffff)
        edges = [0, 1, 0x7FFFFFFF, 0x80000000, 0xFFFFFFFE, 0xFFFFFFFF]
        nlimbs = rng.randint(2, 6)
        v = 0
        for _ in range(nlimbs):
            v = (v << 32) | rng.choice(edges)
        return -v if rng.random() < 0.5 else v
    else:
        bits = rng.randint(40, 260)
        v = rng.getrandbits(bits)
        return -v if rng.random() < 0.5 else v


def gen_numerics(rng: random.Random, idx: int) -> str:
    variant = idx % 5

    if variant == 0:
        # Sized Int8/16/32/64 & Word8/16/32/64 arithmetic, overflow, shifts, bits, conversions
        xs = [rng.randint(-300, 300) for _ in range(6)]
        shifts = [rng.randint(0, 70) for _ in range(6)]
        return f"""module Main where
import Data.Int
import Data.Word
import Data.Bits

testSigned :: (Bounded a, Integral a, FiniteBits a, Show a) => [a] -> String
testSigned xs = show
  [ ( x + y, x - y, x * y, negate x, abs x, signum x
    , if y == 0 || (x == minBound && y == -1) then (0, 0) else quotRem x y
    , if y == 0 || (x == minBound && y == -1) then (0, 0) else divMod x y
    , x .&. y, x .|. y, xor x y, complement x
    , popCount x, countLeadingZeros x, countTrailingZeros x
    )
  | x <- xs, y <- xs
  ]

testUnsigned :: (Bounded a, Integral a, FiniteBits a, Show a) => [a] -> String
testUnsigned xs = show
  [ ( x + y, x - y, x * y, negate x
    , if y == 0 then (0, 0) else quotRem x y
    , if y == 0 then (0, 0) else divMod x y
    , x .&. y, x .|. y, xor x y, complement x
    , popCount x, countLeadingZeros x, countTrailingZeros x
    )
  | x <- xs, y <- xs
  ]

testShifts :: (FiniteBits a, Show a) => a -> [Int] -> String
testShifts x ss = show
  [ (shiftL x s, shiftR x s, rotateL x s, rotateR x s, testBit x (s `mod` finiteBitSize x))
  | s <- ss
  ]

main :: IO ()
main = do
  let i8s  = [minBound, minBound + 1, -1, 0, 1, maxBound, fromIntegral ({hs_int(xs[0])})] :: [Int8]
      i16s = [minBound, -1, 0, 1, maxBound, fromIntegral ({hs_int(xs[1])})] :: [Int16]
      i32s = [minBound, -1, 0, 1, maxBound, fromIntegral ({hs_int(xs[2])}) * 100000] :: [Int32]
      i64s = [minBound, -1, 0, 1, maxBound, fromIntegral ({hs_int(xs[3])}) * 100000000000] :: [Int64]
      w8s  = [minBound, 1, 127, 128, maxBound, fromIntegral ({hs_int(xs[4])})] :: [Word8]
      w16s = [minBound, 1, 32768, maxBound, fromIntegral ({hs_int(xs[5])})] :: [Word16]
      w32s = [minBound, 1, 0x80000000, maxBound, fromIntegral ({hs_int(xs[0])}) * 70000] :: [Word32]
      w64s = [minBound, 1, 0x8000000000000000, maxBound, fromIntegral ({hs_int(xs[1])}) * 1000000000000] :: [Word64]
  putStrLn (testSigned i8s)
  putStrLn (testSigned i16s)
  putStrLn (testSigned i32s)
  putStrLn (testSigned i64s)
  putStrLn (testUnsigned w8s)
  putStrLn (testUnsigned w16s)
  putStrLn (testUnsigned w32s)
  putStrLn (testUnsigned w64s)
  let ss = [0, 1, 7, 8, 15, 16, 31, 32, 63, 64] ++ {shifts!r}
  putStrLn (testShifts (head i8s) ss)
  putStrLn (testShifts (last i32s) ss)
  putStrLn (testShifts (last i64s) ss)
  putStrLn (testShifts (last w8s) ss)
  putStrLn (testShifts (last w32s) ss)
  putStrLn (testShifts (last w64s) ss)
  -- Cross-width fromIntegral conversions
  print [ (fromIntegral x :: Int8, fromIntegral x :: Word8, fromIntegral x :: Int16, fromIntegral x :: Word16, fromIntegral x :: Int32, fromIntegral x :: Word32, fromIntegral x :: Word64)
        | x <- i64s ]
"""

    elif variant == 1:
        # Heavy BigInt (Integer) arithmetic: quotRem, divMod, gcd, mul, pow, show/read
        bigs = [rand_bigint(rng) for _ in range(8)]
        return f"""module Main where

bigs :: [Integer]
bigs = {bigs!r}

main :: IO ()
main = do
  print [ (a + b, a - b, a * b, compare a b, a == b) | a <- bigs, b <- bigs ]
  print [ (quotRem a b, divMod a b, gcd a b) | a <- bigs, b <- bigs, b /= 0 ]
  print [ (negate a, abs a, signum a, read (show a) == a) | a <- bigs ]
  print [ a ^ e | a <- take 4 bigs, e <- [0::Int, 1, 2, 3, 5] ]
  print [ (fromInteger a :: Int, fromInteger a :: Word) | a <- bigs ]
"""

    elif variant == 2:
        # Heavy BigInt (Integer) bitwise + shifts + popCount + testBit + huge shifts!
        bigs = [rand_bigint(rng) for _ in range(6)]
        shifts = [0, 1, 7, 31, 32, 33, 63, 64, 65, 96, 128, 256, 512, 1000, 100000]
        bit_idxs = sorted(set([0, 1, 31, 32, 63, 64, 65, 127, 128, 255] + [rng.randint(0, 300) for _ in range(6)]))
        return f"""module Main where
import Data.Bits

bigs :: [Integer]
bigs = {bigs!r}

main :: IO ()
main = do
  print [ (a .&. b, a .|. b, xor a b) | a <- bigs, b <- bigs ]
  print [ (complement a, popCount a) | a <- bigs ]
  print [ (shiftL a s, shiftR a s) | a <- bigs, s <- [0, 1, 5, 31, 32, 33, 63, 64, 65, 100] ]
  print [ shiftR a s | a <- bigs, s <- {shifts!r} ]
  print [ shift a s | a <- take 3 bigs, s <- [-128, -64, -32, -1, 0, 1, 32, 64] ]
  print [ [testBit a i | i <- {bit_idxs!r}] | a <- bigs ]
  print [ (setBit a i, clearBit a i, complementBit a i) | a <- take 3 bigs, i <- [0, 31, 32, 64, 100] ]
  print [ bit i :: Integer | i <- [0, 1, 31, 32, 63, 64, 65, 128] ]
"""

    elif variant == 3:
        # Integer & Natural -> Double / Float rounding boundaries (sticky bit, overflow, subnormals)
        # + Float/Double special values (NaN, -0.0, Inf, encodeFloat/decodeFloat)
        rand_bigs = [rand_bigint(rng) for _ in range(5)]
        return f"""module Main where
import Data.Bits (shiftR, testBit)
import Data.Word
import Numeric.Natural (Natural)
import GHC.Float (castDoubleToWord64, castFloatToWord32)

edgeInts :: [Integer]
edgeInts =
  [ 0, 1, -1
  , 2^53, 2^53 + 1, 2^53 + 2, 2^53 + 3
  , 2^64, 2^64 + 1, 2^64 + 2^11, 2^64 + 2^11 + 1, -(2^64 + 2^11 + 1)
  , 2^65 + 2^12, 2^65 + 2^12 + 1, 2^65 + 2^12 - 1
  , 2^100 + 2^47 + 1, -(2^100 + 2^47 + 1)
  , 2^1023, 2^1024 - 2^971, 2^1024 - 2^971 - 1, 2^1024 - 1, 2^1024, -(2^1024)
  , 2^1088, 2^2000
  ] ++ {rand_bigs!r}

showD :: Double -> (Word64, Bool, Bool, Bool, Bool)
showD x = (if isNaN x then 0x7ff8000000000000 else castDoubleToWord64 x, isNaN x, isInfinite x, isNegativeZero x, isDenormalized x)

showF :: Float -> (Word32, Bool, Bool, Bool, Bool)
showF x = (if isNaN x then 0x7fc00000 else castFloatToWord32 x, isNaN x, isInfinite x, isNegativeZero x, isDenormalized x)

main :: IO ()
main = do
  print [ (showD (fromInteger n), showF (fromInteger n)) | n <- edgeInts ]
  -- Natural -> Double calls naturalToDouble# -> BigInt::to_f64 directly!
  print [ showD (fromIntegral (fromInteger (abs n) :: Natural)) | n <- edgeInts ]
  -- encodeFloat on <=53-bit mantissas (exact significands across subnormal/normal/overflow exponents)
  print [ showD (encodeFloat m e) | m <- [0, 1, -1, 2^52, 2^53 - 1, -(2^53 - 1)], e <- [-1100, -1075, -1074, -1022, -53, 0, 53, 971, 1023, 1024] ]
  -- Huge shiftR and testBit on Integer (must be O(1), no divisor allocation)
  print [ (shiftR n 1000000, testBit n 1000000) | n <- [0 :: Integer, 1, -1, 2^100, -(2^100) - 1] ]
  let ds :: [Double]
      ds = [0.0, -0.0, 1.0, -1.0, 1/0, -1/0, 0/0, 5e-324, 2.2250738585072014e-308, 1.7976931348623157e308, 1.5, -1.5, 2.5, -2.5]
  print [ showD d | d <- ds ]
  print [ (x == y, x /= y, x < y, x <= y, x > y, x >= y) | x <- take 7 ds, y <- take 7 ds ]
  print [ (decodeFloat d, showD (uncurry encodeFloat (decodeFloat d))) | d <- ds, not (isNaN d), not (isInfinite d) ]
  print [ (showD (scaleFloat k d)) | d <- [1.0, -1.0, 5e-324, 1.5], k <- [-1100, -1074, -500, 0, 500, 1023, 1024, 2000] ]
  print [ (truncate d :: Integer, round d :: Integer, floor d :: Integer, ceiling d :: Integer) | d <- [0.0, -0.0, 1.5, -1.5, 2.5, -2.5, 1e20, -1e20] ]
"""

    else:
        # Float/Double encodeFloat, decodeFloat, realToFrac, Rational conversions
        mantissas = [rng.randint(-100000, 100000) for _ in range(6)] + [0, 1, -1, 2**52, 2**53 - 1, -(2**53 - 1)]
        exps = [-1100, -1075, -1074, -1022, -53, -1, 0, 1, 53, 971, 1023, 1024, 2000]
        return f"""module Main where
import Data.Word
import GHC.Float (castDoubleToWord64, castFloatToWord32, float2Double, double2Float)

bitsD :: Double -> Word64
bitsD x = if isNaN x then 0x7ff8000000000000 else castDoubleToWord64 x

bitsF :: Float -> Word32
bitsF x = if isNaN x then 0x7fc00000 else castFloatToWord32 x

{{-# NOINLINE idF #-}}
idF :: Float -> Float
idF x = x

main :: IO ()
main = do
  print [ bitsD (encodeFloat m e) | m <- {mantissas!r}, e <- {exps!r} ]
  print [ bitsF (encodeFloat m e) | m <- take 6 {mantissas!r}, e <- [-160, -149, -126, -1, 0, 1, 127, 128, 200] ]
  -- NOINLINE idF prevents GHC -O2 float2Double(fromRational) literal fusion rule
  let fs :: [Float]
      fs = map idF [0.0, -0.0, 1.0, -1.0, 1.4e-45, 1.17549435e-38, 3.4028235e38, 1/0, -1/0, 0/0]
  print [ (bitsD (float2Double f), bitsF (double2Float (float2Double f))) | f <- fs ]
  print [ (exponent d, bitsD (significand d)) | d <- [1.0, -1.0, 0.5, 2.0, 5e-324, 3.141592653589793 :: Double] ]
  print [ (fromRational (toRational d) == d, bitsD (fromRational (toRational d))) | d <- [0.0, -1.5, 5e-324, 1.7976931348623157e308 :: Double] ]
"""


# ---------------------------------------------------------------------------
# Family 4: Concurrency, STM, Masking & Exceptions (conc.rs / sched.rs)
# ---------------------------------------------------------------------------

def gen_concurrency(rng: random.Random, idx: int) -> str:
    variant = idx % 7
    n = rng.randint(3, 8)
    vals = [rng.randint(1, 50) for _ in range(n)]

    if variant == 0:
        # MVar: multiple readers + taker blocked on empty MVar, FIFO putters on full MVar, try* ops
        return f"""module Main where
import Control.Concurrent
import Control.Monad (forM_, replicateM)

main :: IO ()
main = do
  -- 1. Multiple readers + one taker blocked on an empty MVar
  mv <- newEmptyMVar :: IO (MVar Int)
  ready1 <- newEmptyMVar
  ready2 <- newEmptyMVar
  ready3 <- newEmptyMVar
  outR1 <- newEmptyMVar
  outR2 <- newEmptyMVar
  outT  <- newEmptyMVar
  _ <- forkIO $ do
    putMVar ready1 ()
    v <- readMVar mv
    putMVar outR1 v
  _ <- forkIO $ do
    putMVar ready2 ()
    v <- readMVar mv
    putMVar outR2 v
  _ <- forkIO $ do
    putMVar ready3 ()
    v <- takeMVar mv
    putMVar outT v
  takeMVar ready1 >> takeMVar ready2 >> takeMVar ready3
  -- Give children a turn to enter readMVar/takeMVar
  replicateM 10 yield
  putMVar mv {vals[0]}
  r1 <- takeMVar outR1
  r2 <- takeMVar outR2
  t1 <- takeMVar outT
  emp <- isEmptyMVar mv
  print (r1, r2, t1, emp)

  -- 2. tryPut / tryRead / tryTake / swapMVar / modifyMVar
  mv2 <- newEmptyMVar :: IO (MVar Int)
  a <- tryTakeMVar mv2
  b <- tryReadMVar mv2
  c <- tryPutMVar mv2 {vals[1]}
  d <- tryPutMVar mv2 {vals[2]}
  e <- tryReadMVar mv2
  f <- swapMVar mv2 {vals[2]}
  g <- modifyMVar mv2 (\\x -> pure (x + 10, x * 2))
  h <- tryTakeMVar mv2
  i <- isEmptyMVar mv2
  print (a, b, c, d, e, f, g, h, i)

  -- 3. Multiple putters queued on a full MVar, drained in order
  mv3 <- newMVar {vals[0]}
  done <- newEmptyMVar
  let seqVals = {vals!r}
  _ <- forkIO $ do
    forM_ seqVals (\\v -> putMVar mv3 v)
    putMVar done ()
  got <- replicateM (length seqVals + 1) (takeMVar mv3)
  takeMVar done
  print got
"""

    elif variant == 1:
        # STM: TVar, retry, orElse rollback, nested orElse, catchSTM rollback, multi-thread wakeup
        return f"""module Main where
import Control.Concurrent
import Control.Exception (Exception, SomeException, try)
import GHC.Conc (TVar, STM, atomically, newTVarIO, readTVar, readTVarIO, writeTVar, retry, orElse, catchSTM, throwSTM)

data MyStmExc = MyStmExc Int deriving (Show, Eq)
instance Exception MyStmExc

main :: IO ()
main = do
  t1 <- newTVarIO (0 :: Int)
  t2 <- newTVarIO (100 :: Int)

  -- 1. orElse rolls back writes of first branch before running second
  res1 <- atomically $
    (do writeTVar t1 {vals[0]}
        writeTVar t2 {vals[1]}
        retry)
    `orElse`
    (do a <- readTVar t1
        b <- readTVar t2
        writeTVar t1 (a + 1)
        pure (a, b))
  v1 <- readTVarIO t1
  v2 <- readTVarIO t2
  print (res1, v1, v2)

  -- 2. Nested 3-level orElse with partial writes
  res2 <- atomically $
    ((writeTVar t1 999 >> retry) `orElse` (writeTVar t2 888 >> retry))
    `orElse`
    (do a <- readTVar t1
        b <- readTVar t2
        writeTVar t2 (b + {vals[2]})
        pure (a, b))
  print =<< ((,,) res2 <$> readTVarIO t1 <*> readTVarIO t2)

  -- 3. catchSTM rolls back writes before handler runs
  res3 <- atomically $
    catchSTM
      (do writeTVar t1 777
          writeTVar t2 666
          throwSTM (MyStmExc {vals[0]}))
      (\\(MyStmExc k) -> do
          a <- readTVar t1
          b <- readTVar t2
          writeTVar t1 (a + k)
          pure (a, b, k))
  print =<< ((,,) res3 <$> readTVarIO t1 <*> readTVarIO t2)

  -- 4. Multi-thread STM retry woken by commit
  gate <- newTVarIO (0 :: Int)
  started <- newEmptyMVar
  finished <- newEmptyMVar
  _ <- forkIO $ do
    putMVar started ()
    x <- atomically $ do
      g <- readTVar gate
      if g < {n} then retry else pure g
    putMVar finished x
  takeMVar started
  yield >> yield
  -- Step-by-step commits; thread only finishes when gate reaches {n}
  mapM_ (\\i -> atomically (writeTVar gate i) >> yield) [1..{n}]
  print =<< takeMVar finished

  -- 5. Uncaught throwSTM rolls back writes visible in IO
  before <- readTVarIO t1
  r <- try (atomically (writeTVar t1 12345 >> throwSTM (MyStmExc 42))) :: IO (Either MyStmExc ())
  after <- readTVarIO t1
  print (before == after, r)
"""

    elif variant == 2:
        # Masking states: mask, uninterruptibleMask, nested mask inside uninterruptibleMask,
        # restore, handler masking state
        return f"""module Main where
import Control.Exception

data Ping = Ping Int deriving (Show, Eq)
instance Exception Ping

main :: IO ()
main = do
  s0 <- getMaskingState
  (s1, s2, s3) <- mask $ \\restore -> do
    a <- getMaskingState
    b <- restore getMaskingState
    c <- uninterruptibleMask $ \\restore2 -> do
      u1 <- getMaskingState
      -- mask inside uninterruptibleMask must NOT downgrade to MaskedInterruptible!
      u2 <- mask $ \\_ -> getMaskingState
      u3 <- restore2 getMaskingState
      pure (u1, u2, u3)
    pure (a, b, c)
  s4 <- getMaskingState
  -- catch handler runs masked when entered unmasked
  hState <- catch (throwIO (Ping {vals[0]}) >> pure Unmasked)
                  (\\(Ping _) -> getMaskingState)
  s5 <- getMaskingState
  -- catch handler preserves MaskedUninterruptible
  hStateU <- uninterruptibleMask_ $
    catch (throwIO (Ping {vals[1]}) >> pure Unmasked)
          (\\(Ping _) -> getMaskingState)
  print (s0, s1, s2, s3, s4, hState, s5, hStateU)
"""

    elif variant == 3:
        # throwTo: to self (masked & unmasked), to dead thread, to masked blocked thread,
        # to masked unblocked thread (blocks thrower until target unmasks!),
        # to uninterruptibly-masked blocked thread (does NOT interrupt MVar!).
        return f"""module Main where
import Control.Concurrent
import Control.Exception
import Control.Monad (replicateM_)

data Boom = Boom Int deriving (Show, Eq)
instance Exception Boom

main :: IO ()
main = do
  me <- myThreadId
  -- 1. throwTo self behaves like throwIO even when masked or uninterruptibly masked
  r1 <- try (throwTo me (Boom 1)) :: IO (Either Boom ())
  r2 <- mask_ (try (throwTo me (Boom 2)) :: IO (Either Boom ()))
  r3 <- uninterruptibleMask_ (try (throwTo me (Boom 3)) :: IO (Either Boom ()))
  print (r1, r2, r3)

  -- 2. throwTo dead thread succeeds silently
  deadDone <- newEmptyMVar
  deadTid <- forkIO (putMVar deadDone ())
  takeMVar deadDone
  replicateM_ 5 yield
  throwTo deadTid (Boom 4)
  putStrLn "dead-ok"

  -- 3. throwTo masked-interruptible thread blocked on takeMVar interrupts it
  mv <- newEmptyMVar :: IO (MVar Int)
  ready <- newEmptyMVar
  out <- newEmptyMVar
  tid <- forkIO $ mask_ $ do
    putMVar ready ()
    r <- try (takeMVar mv) :: IO (Either Boom Int)
    putMVar out r
  takeMVar ready
  replicateM_ 5 yield
  throwTo tid (Boom {vals[0]})
  print =<< takeMVar out

  -- 4. throwTo masked-uninterruptible thread blocked on takeMVar does NOT interrupt MVar
  mvU <- newEmptyMVar :: IO (MVar Int)
  readyU <- newEmptyMVar
  gotMVar <- newEmptyMVar
  outU <- newEmptyMVar
  tidU <- forkIO $ do
    r <- try (uninterruptibleMask_ $ do
      putMVar readyU ()
      v <- takeMVar mvU
      putMVar gotMVar v
      pure v) :: IO (Either Boom Int)
    putMVar outU r
  takeMVar readyU
  replicateM_ 5 yield
  -- Fork thrower (it will block until tidU leaves uninterruptibleMask_)
  throwDone <- newEmptyMVar
  _ <- forkIO $ do
    throwTo tidU (Boom {vals[1]})
    putMVar throwDone ()
  replicateM_ 5 yield
  -- Now unblock mvU so tidU gets the value and exits uninterruptibleMask_
  putMVar mvU {vals[2]}
  v <- takeMVar gotMVar
  rU <- takeMVar outU
  takeMVar throwDone
  print (v, rU)
"""

    elif variant == 4:
        # bracket, bracketOnError, finally, onException, catches, SomeException hierarchy
        return f"""module Main where
import Control.Exception
import Data.IORef

data E1 = E1 Int deriving (Show, Eq)
data E2 = E2 String deriving (Show, Eq)
instance Exception E1
instance Exception E2

main :: IO ()
main = do
  logRef <- newIORef ([] :: [String])
  let push s = modifyIORef' logRef (++ [s])

  -- Normal bracket
  x <- bracket (push "acq1" >> pure {vals[0]})
               (\\v -> push ("rel1:" ++ show v))
               (\\v -> push "use1" >> pure (v + 1))
  -- Failing bracket
  r1 <- try (bracket (push "acq2" >> pure {vals[1]})
                     (\\v -> push ("rel2:" ++ show v))
                     (\\_ -> push "use2" >> throwIO (E1 {vals[2]}) >> pure (0 :: Int)))
        :: IO (Either E1 Int)
  -- bracketOnError (normal vs error)
  _ <- bracketOnError (push "bo1" >> pure ()) (\\_ -> push "bo1-rel") (\\_ -> push "bo1-use")
  r2 <- try (bracketOnError (push "bo2" >> pure ()) (\\_ -> push "bo2-rel") (\\_ -> throwIO (E2 "hi")))
        :: IO (Either E2 ())
  -- catches hierarchy
  c1 <- catches (throwIO (E1 7) >> pure "none")
          [ Handler (\\(E2 s) -> pure ("E2:" ++ s))
          , Handler (\\(E1 k) -> pure ("E1:" ++ show k))
          ]
  c2 <- catches (throwIO (E2 "yo") >> pure "none")
          [ Handler (\\(E1 k) -> pure ("E1:" ++ show k))
          , Handler (\\(e :: SomeException) -> pure ("ANY:" ++ show e))
          ]
  -- onException & finally
  r3 <- try ((push "body" >> throwIO (E1 9)) `onException` push "onExc" `finally` push "fin")
        :: IO (Either E1 ())
  logs <- readIORef logRef
  print (x, r1, r2, c1, c2, r3)
  print logs
"""

    elif variant == 5:
        # BlockedIndefinitelyOnMVar and BlockedIndefinitelyOnSTM caught in main thread
        return f"""module Main where
import Control.Concurrent
import Control.Exception
import GHC.Conc (atomically, retry)

main :: IO ()
main = do
  r1 <- try (newEmptyMVar >>= (takeMVar :: MVar Int -> IO Int))
        :: IO (Either BlockedIndefinitelyOnMVar Int)
  putStrLn $ either (const "caught-mvar") (const "unexpected") r1

  r2 <- try (atomically retry) :: IO (Either BlockedIndefinitelyOnSTM Int)
  putStrLn $ either (const "caught-stm") (const "unexpected") r2
"""

    else:
        # Ring of N threads passing tokens via MVars + throwTo with thunk exception
        return f"""module Main where
import Control.Concurrent
import Control.Exception
import Control.Monad (forM_, replicateM)

data TokExc = TokExc Int deriving (Show, Eq)
instance Exception TokExc

main :: IO ()
main = do
  let n = {n}
  mvs <- replicateM n (newEmptyMVar :: IO (MVar Int))
  done <- newEmptyMVar
  forM_ [0 .. n - 1] $ \\i -> do
    let inp = mvs !! i
        out = mvs !! ((i + 1) `mod` n)
    if i == n - 1
      then forkIO $ do
             v <- takeMVar inp
             putMVar done (v + i + {vals[0]})
      else forkIO $ do
             v <- takeMVar inp
             putMVar out (v + i + 1)
  putMVar (head mvs) {vals[1]}
  print =<< takeMVar done

  -- Masked thread receives throwTo only upon unmasking, with a computed thunk exception
  ready <- newEmptyMVar
  unmaskNow <- newEmptyMVar
  res <- newEmptyMVar
  tid <- forkIO $ do
    r <- try (mask $ \\restore -> do
      putMVar ready ()
      -- Wait uninterruptibly on unmaskNow, then restore
      uninterruptibleMask_ (takeMVar unmaskNow)
      restore (pure ())) :: IO (Either TokExc ())
    putMVar res r
  takeMVar ready
  replicateM 5 yield
  throwDone <- newEmptyMVar
  _ <- forkIO $ do
    let exc = TokExc ({vals[0]} * 3 + {vals[1]})
    throwTo tid exc
    putMVar throwDone ()
  replicateM 5 yield
  putMVar unmaskNow ()
  r <- takeMVar res
  takeMVar throwDone
  print r

  -- throwTo with bottom SomeException to dead thread must NOT force exception in thrower
  deadDone <- newEmptyMVar
  deadTid <- forkIO (putMVar deadDone ())
  takeMVar deadDone
  replicateM 5 yield
  rd <- try (throwTo deadTid (error "dead-bottom" :: SomeException)) :: IO (Either SomeException ())
  putStrLn $ either (const "dead-thrower-err") (const "dead-thrower-ok") rd

  -- throwTo with bottom exception to live thread: thrower succeeds, target catches cleanly
  mvB <- newEmptyMVar :: IO (MVar ())
  doneB <- newEmptyMVar :: IO (MVar String)
  tidB <- forkIO $ do
    rB <- try (takeMVar mvB) :: IO (Either SomeException ())
    case rB of
      Left (SomeException e) -> do
        rEv <- try (evaluate (length (show e))) :: IO (Either ErrorCall Int)
        putMVar doneB $ either (const "target-caught-bottom") (const "target-show-ok") rEv
      Right () -> putMVar doneB "target-ok"
  replicateM 5 yield
  rb <- try (throwTo tidB (error "throw-bottom" :: TokExc)) :: IO (Either ErrorCall ())
  putMVar mvB ()
  resB <- takeMVar doneB
  putStrLn $ either (const "thrower-caught-bottom") (const "thrower-ok") rb ++ ":" ++ resB
"""


# ---------------------------------------------------------------------------
# Family 5: UnboxedTuples, UnboxedSums, IORef, STRef, ByteArray#/MutableByteArray#
# ---------------------------------------------------------------------------

def gen_unboxed_mem(rng: random.Random, idx: int) -> str:
    variant = idx % 5
    xs = [rng.randint(-100, 100) for _ in range(8)]
    bs = [rng.randint(0, 255) for _ in range(16)]

    if variant == 0:
        # UnboxedTuples: nested, recursive, mixed boxed & unboxed fields
        return f"""{{-# LANGUAGE UnboxedTuples, MagicHash, BangPatterns #-}}
module Main where
import GHC.Exts

divModU :: Int# -> Int# -> (# Int#, Int# #)
divModU a# b# = (# quotInt# a# b#, remInt# a# b# #)

sumStats :: [Int] -> (# Int#, Int#, (# Int, Int #) #)
sumStats = go 0# 0# 0 1000000
  where
    go s# c# mx mn [] = (# s#, c#, (# mx, mn #) #)
    go s# c# mx mn (I# x# : rest) =
      let x = I# x#
      in go (s# +# x#) (c# +# 1#) (max mx x) (min mn x) rest

main :: IO ()
main = do
  let !(# q#, r# #) = divModU {xs[0]}# {abs(xs[1]) + 1}#
  print (I# q#, I# r#)
  let !(# s#, c#, (# mx, mn #) #) = sumStats {xs!r}
  print (I# s#, I# c#, mx, mn)
"""

    elif variant == 1:
        # UnboxedSums: boxed & unboxed alternatives, nested sums, HOFs
        return f"""{{-# LANGUAGE UnboxedSums, UnboxedTuples, MagicHash, BangPatterns #-}}
module Main where
import GHC.Exts

type MySum = (# Int# | Bool | (# Int, Char #) #)

mkSum :: Int -> MySum
mkSum n = case n `mod` 3 of
  0 -> (# n# | | #) where !(I# n#) = n * 2
  1 -> (# | even n | #)
  _ -> (# | | (# n + 1, toEnum (65 + (abs n `mod` 26)) #) #)

useSum :: MySum -> Int
useSum (# x# | | #) = I# (x# +# 10#)
useSum (# | b | #) = if b then 100 else -100
useSum (# | | (# k, c #) #) = k + fromEnum c

mapSum :: (Int -> MySum) -> [Int] -> [Int]
mapSum f = map (\\x -> useSum (f x))

main :: IO ()
main = do
  print (mapSum mkSum {xs!r})
  let s1 :: (# Int# | Double# #)
      s1 = (# {xs[0]}# | #)
      s2 :: (# Int# | Double# #)
      s2 = (# | {float(xs[1]) + 0.5}## #)
      elim :: (# Int# | Double# #) -> Double
      elim (# i# | #) = fromIntegral (I# i#)
      elim (# | d# #) = D# d#
  print (elim s1, elim s2)
"""

    elif variant == 2:
        # IORef & STRef: lazy vs strict modify, atomicModifyIORef, runST sorting/mutation
        return f"""{{-# LANGUAGE BangPatterns #-}}
module Main where
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_)
import Control.Monad.ST
import Data.IORef
import Data.STRef

stAcc :: [Int] -> (Int, Int)
stAcc ys = runST $ do
  rSum <- newSTRef (0 :: Int)
  rProd <- newSTRef (1 :: Int)
  forM_ ys $ \\y -> do
    modifySTRef' rSum (+ y)
    modifySTRef' rProd (\\p -> (p * (y + 3)) `mod` 1000003)
  (,) <$> readSTRef rSum <*> readSTRef rProd

main :: IO ()
main = do
  r <- newIORef ({hs_int(xs[0])} :: Int)
  modifyIORef r (+ {hs_int(xs[1])})
  a <- readIORef r
  modifyIORef' r (* 3)
  b <- readIORef r
  old1 <- atomicModifyIORef r (\\v -> (v - {hs_int(xs[2])}, v))
  old2 <- atomicModifyIORef' r (\\v -> (v + {hs_int(xs[3])}, v * 2))
  c <- readIORef r
  print (a, b, old1, old2, c)
  -- Lazy modifyIORef must not force unused thunk; strict modifyIORef' must force it
  r2 <- newIORef (0 :: Int)
  modifyIORef r2 (\\_ -> error "lazy-ref")
  writeIORef r2 42
  print =<< readIORef r2
  e <- try (modifyIORef' r2 (\\_ -> error "strict-ref")) :: IO (Either SomeException ())
  print (either (const "ERR") (const "OK") e)
  print (stAcc {xs!r})
"""

    elif variant == 3:
        # ByteArray# / MutableByteArray# Int array & Word8 array ops
        return f"""{{-# LANGUAGE MagicHash, UnboxedTuples #-}}
module Main where
import GHC.Exts
import GHC.ST

runByteArrTest :: [Int] -> ([Int], [Word], Int, Int)
runByteArrTest vals = runST $ ST $ \\s0 ->
  let n = length vals
      !(I# n#) = n
      bytes# = n# *# 8#
  in case newByteArray# bytes# s0 of
    (# s1, mba1 #) ->
      let writeLoop [] _ s = s
          writeLoop (I# v# : rest) i# s =
            case writeIntArray# mba1 i# v# s of
              s' -> writeLoop rest (i# +# 1#) s'
          s2 = writeLoop vals 0# s1
      in case newByteArray# bytes# s2 of
        (# s3, mba2 #) ->
          case copyMutableByteArray# mba1 0# mba2 0# bytes# s3 of
            s4 -> case unsafeFreezeByteArray# mba1 s4 of
              (# s5, ba1 #) -> case unsafeFreezeByteArray# mba2 s5 of
                (# s6, ba2 #) ->
                  let cmp = I# (compareByteArrays# ba1 0# ba2 0# bytes#)
                      sz  = I# (sizeofByteArray# ba1)
                      readInts i# | isTrue# (i# >=# n#) = []
                                  | otherwise = I# (indexIntArray# ba1 i#) : readInts (i# +# 1#)
                      readBytes i# | isTrue# (i# >=# 8#) = []
                                   | otherwise = W# (word8ToWord# (indexWord8Array# ba2 i#)) : readBytes (i# +# 1#)
                  in (# s6, (readInts 0#, readBytes 0#, cmp, sz) #)

main :: IO ()
main = print (runByteArrTest {xs!r})
"""

    else:
        # MutableByteArray# setByteArray#, resizeMutableByteArray#, shrinkMutableByteArray#, compareByteArrays#
        return f"""{{-# LANGUAGE MagicHash, UnboxedTuples #-}}
module Main where
import GHC.Exts
import GHC.ST

byteOps :: [Int] -> ([Int], Int, Int, Int)
byteOps bs = runST $ ST $ \\s0 ->
  case newByteArray# 32# s0 of
    (# s1, mba #) ->
      case setByteArray# mba 0# 32# 0x5A# s1 of
        s2 ->
          let writeB [] _ s = s
              writeB (I# v# : rs) i# s =
                case writeWord8Array# mba i# (wordToWord8# (int2Word# v#)) s of
                  s' -> writeB rs (i# +# 1#) s'
              s3 = writeB bs 0# s2
          in case shrinkMutableByteArray# mba 16# s3 of
            s4 -> case unsafeFreezeByteArray# mba s4 of
              (# s5, ba #) ->
                let sz1 = I# (sizeofByteArray# ba)
                    readAll i# | isTrue# (i# >=# 16#) = []
                               | otherwise = I# (word2Int# (word8ToWord# (indexWord8Array# ba i#))) : readAll (i# +# 1#)
                in case newByteArray# 16# s5 of
                  (# s6, mba2 #) ->
                    case copyByteArray# ba 0# mba2 0# 16# s6 of
                      s7 -> case writeWord8Array# mba2 15# (wordToWord8# (int2Word# 0#)) s7 of
                        s8 -> case unsafeFreezeByteArray# mba2 s8 of
                          (# s9, ba2 #) ->
                            let cmpSame = I# (compareByteArrays# ba 0# ba 0# 16#)
                                cmpDiff = signum (I# (compareByteArrays# ba 0# ba2 0# 16#))
                            in (# s9, (readAll 0#, sz1, cmpSame, cmpDiff) #)

main :: IO ()
main = print (byteOps {bs[:12]!r})
"""


GENERATORS = {
    "patterns": gen_patterns,
    "strictness": gen_strictness,
    "numerics": gen_numerics,
    "concurrency": gen_concurrency,
    "unboxed_mem": gen_unboxed_mem,
}


# ---------------------------------------------------------------------------
# 5-Way Runner
# ---------------------------------------------------------------------------

@dataclasses.dataclass
class ModeResult:
    mode: str
    compile_ok: bool
    exit_code: Optional[int]
    timed_out: bool
    stdout: str
    stderr: str
    compile_err: str


def run_proc(cmd: List[str], cwd: str, timeout: int, env: Optional[Dict[str, str]] = None) -> Tuple[Optional[int], bool, str, str]:
    try:
        p = subprocess.run(
            cmd,
            cwd=cwd,
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=timeout,
        )
        return (
            p.returncode,
            False,
            p.stdout.decode("utf-8", "replace"),
            p.stderr.decode("utf-8", "replace"),
        )
    except subprocess.TimeoutExpired as e:
        out = (e.stdout or b"").decode("utf-8", "replace") if isinstance(e.stdout, bytes) else (e.stdout or "")
        err = (e.stderr or b"").decode("utf-8", "replace") if isinstance(e.stderr, bytes) else (e.stderr or "")
        return (None, True, out, err)


def first_diff_snippet(exp: str, got: str) -> dict:
    n = min(len(exp), len(got))
    for i in range(n):
        if exp[i] != got[i]:
            return {
                "offset": i,
                "expected_ctx": exp[max(0, i - 30):i + 90],
                "got_ctx": got[max(0, i - 30):i + 90],
            }
    return {
        "offset": n,
        "expected_len": len(exp),
        "got_len": len(got),
        "expected_tail": exp[max(0, n - 30):n + 90],
        "got_tail": got[max(0, n - 30):n + 90],
    }


def run_one_mode(
    mode: str,
    src_path: str,
    work_dir: str,
    ghc: str,
    hsc: str,
    compile_timeout: int,
    run_timeout: int,
    lint: bool,
) -> ModeResult:
    lint_flags = ["-dcore-lint"] if lint else []

    if mode == "ghc-O2":
        exe = os.path.join(work_dir, "prog_ghc")
        rc, to, out, err = run_proc(
            [ghc, "-O2", "-fforce-recomp", "-v0", "-outputdir", work_dir, src_path, "-o", exe],
            cwd=work_dir,
            timeout=compile_timeout,
        )
        if to:
            return ModeResult(mode, False, None, True, "", "", f"compile timed out after {compile_timeout}s")
        if rc != 0:
            return ModeResult(mode, False, rc, False, "", "", out + err)
        rc, to, out, err = run_proc([exe], cwd=work_dir, timeout=run_timeout)
        try:
            os.remove(exe)
        except OSError:
            pass
        return ModeResult(mode, True, rc, to, out, err, "")

    elif mode == "hsc-interp":
        rc, to, out, err = run_proc(
            [hsc, "--run", *lint_flags, src_path],
            cwd=work_dir,
            timeout=compile_timeout,
        )
        return ModeResult(mode, True, rc, to, out, err, "")

    else:
        opt = "-" + mode.split("-")[-1]  # -O0 / -O1 / -O2
        exe = os.path.join(work_dir, f"prog_{mode}")
        rc, to, out, err = run_proc(
            [hsc, "--native", opt, *lint_flags, src_path, "-o", exe],
            cwd=work_dir,
            timeout=compile_timeout,
        )
        if to:
            return ModeResult(mode, False, None, True, "", "", f"compile timed out after {compile_timeout}s")
        if rc != 0:
            return ModeResult(mode, False, rc, False, "", "", out + err)
        rc, to, out, err = run_proc([exe], cwd=work_dir, timeout=run_timeout)
        try:
            os.remove(exe)
        except OSError:
            pass
        return ModeResult(mode, True, rc, to, out, err, "")


def test_case(args_tuple) -> dict:
    case_id, family, idx, src, ghc, hsc, compile_timeout, run_timeout, lint, save_dir, tmp_root = args_tuple
    work_dir = tempfile.mkdtemp(prefix=f"fuzz_{case_id}_", dir=tmp_root)
    try:
        src_path = os.path.join(work_dir, "Main.hs")
        with open(src_path, "w", encoding="utf-8") as f:
            f.write(src)

        oracle = run_one_mode("ghc-O2", src_path, work_dir, ghc, hsc, compile_timeout, run_timeout, False)
        if not oracle.compile_ok or oracle.timed_out or oracle.exit_code != 0:
            res = {
                "id": case_id,
                "family": family,
                "status": "oracle_fail",
                "oracle_compile_ok": oracle.compile_ok,
                "oracle_exit": oracle.exit_code,
                "oracle_err": (oracle.compile_err or oracle.stderr)[:500],
            }
            if save_dir:
                p = os.path.join(save_dir, f"oracle_fail_{case_id}.hs")
                with open(p, "w", encoding="utf-8") as f:
                    f.write(src)
            return res

        modes = ["hsc-interp", "hsc-native-O0", "hsc-native-O1", "hsc-native-O2"]
        mismatches = {}
        for m in modes:
            r = run_one_mode(m, src_path, work_dir, ghc, hsc, compile_timeout, run_timeout, lint)
            if not r.compile_ok:
                if r.timed_out:
                    kind = "compile_timeout"
                elif "Core lint" in r.compile_err:
                    kind = "lint_fail"
                else:
                    kind = "compile_fail"
                mismatches[m] = {"kind": kind, "detail": r.compile_err[:600]}
            elif r.timed_out:
                mismatches[m] = {"kind": "run_timeout", "detail": f"run timed out after {run_timeout}s"}
            elif r.exit_code != oracle.exit_code:
                kind = "lint_fail" if "Core lint" in r.stderr else "exit_mismatch"
                mismatches[m] = {
                    "kind": kind,
                    "expected_exit": oracle.exit_code,
                    "got_exit": r.exit_code,
                    "stderr": r.stderr[:600],
                    "stdout": r.stdout[:300],
                }
            elif r.stdout != oracle.stdout:
                mismatches[m] = {
                    "kind": "stdout_mismatch",
                    "diff": first_diff_snippet(oracle.stdout, r.stdout),
                    "stderr": r.stderr[:200],
                }
            elif r.stderr != oracle.stderr:
                mismatches[m] = {
                    "kind": "stderr_mismatch",
                    "diff": first_diff_snippet(oracle.stderr, r.stderr),
                }

        if mismatches:
            if save_dir:
                p = os.path.join(save_dir, f"{case_id}.hs")
                with open(p, "w", encoding="utf-8") as f:
                    f.write(src)
                with open(os.path.join(save_dir, f"{case_id}.json"), "w", encoding="utf-8") as f:
                    json.dump({"id": case_id, "family": family, "mismatches": mismatches}, f, indent=2)
            return {
                "id": case_id,
                "family": family,
                "status": "fail",
                "mismatches": mismatches,
            }
        return {"id": case_id, "family": family, "status": "pass"}
    finally:
        shutil.rmtree(work_dir, ignore_errors=True)


def main() -> int:
    ap = argparse.ArgumentParser(description="5-Way Differential Fuzzer for hsc vs GHC")
    ap.add_argument("--hsc", default="target/release/hsc", help="Path to hsc binary")
    ap.add_argument("--ghc", default="ghc", help="Path to ghc binary")
    ap.add_argument("--count", type=int, default=550, help="Total programs to generate")
    ap.add_argument("--seed", type=int, default=20260303, help="PRNG seed")
    ap.add_argument("--workers", type=int, default=8, help="Parallel worker processes")
    ap.add_argument("--compile-timeout", type=int, default=120, help="Per-compile timeout in seconds")
    ap.add_argument("--run-timeout", type=int, default=20, help="Per-run timeout in seconds")
    ap.add_argument("--families", default="all", help="Comma-separated families or 'all'")
    ap.add_argument("--no-lint", action="store_true", help="Disable -dcore-lint")
    ap.add_argument("--out", default="", help="Directory to save failing reproducers and report")
    ap.add_argument("--tmp", default="/dev/shm" if os.path.isdir("/dev/shm") else None, help="Temp directory root")
    args = ap.parse_args()

    hsc = os.path.abspath(args.hsc)
    ghc = shutil.which(args.ghc) or args.ghc
    if not os.path.isfile(hsc):
        print(f"error: hsc binary not found at {hsc}", file=sys.stderr)
        return 2

    if args.families == "all":
        fams = list(GENERATORS.keys())
    else:
        fams = [f.strip() for f in args.families.split(",") if f.strip()]
        for f in fams:
            if f not in GENERATORS:
                print(f"error: unknown family {f!r}, choose from {list(GENERATORS)}", file=sys.stderr)
                return 2

    save_dir = None
    if args.out:
        save_dir = os.path.abspath(args.out)
        os.makedirs(save_dir, exist_ok=True)

    rng = random.Random(args.seed)
    tasks = []
    per_fam_idx = {f: 0 for f in fams}
    for i in range(args.count):
        fam = fams[i % len(fams)]
        idx = per_fam_idx[fam]
        per_fam_idx[fam] += 1
        sub_rng = random.Random(rng.getrandbits(64))
        src = GENERATORS[fam](sub_rng, idx)
        case_id = f"{fam}_{idx:04d}"
        tasks.append((case_id, fam, idx, src, ghc, hsc, args.compile_timeout, args.run_timeout, not args.no_lint, save_dir, args.tmp))

    t0 = time.time()
    passed = 0
    failed = 0
    oracle_failed = 0
    by_family: Dict[str, Dict[str, int]] = {f: {"pass": 0, "fail": 0, "oracle_fail": 0} for f in fams}
    by_mode_kind: Dict[Tuple[str, str], int] = {}
    failures = []

    print(f"Running {len(tasks)} 5-way differential fuzz tests (seed={args.seed}, workers={args.workers}, lint={not args.no_lint})...", flush=True)
    with concurrent.futures.ProcessPoolExecutor(max_workers=args.workers) as ex:
        for idx_done, res in enumerate(ex.map(test_case, tasks), 1):
            st = res["status"]
            fam = res["family"]
            by_family[fam][st] += 1
            if st == "pass":
                passed += 1
            elif st == "oracle_fail":
                oracle_failed += 1
                failures.append(res)
            else:
                failed += 1
                failures.append(res)
                for mode, info in res["mismatches"].items():
                    key = (mode, info["kind"])
                    by_mode_kind[key] = by_mode_kind.get(key, 0) + 1
            if idx_done % 50 == 0 or idx_done == len(tasks):
                dt = time.time() - t0
                print(
                    f"  [{idx_done}/{len(tasks)}] pass={passed} fail={failed} oracle_fail={oracle_failed} ({dt:.1f}s)",
                    flush=True,
                )

    elapsed = time.time() - t0
    print("\n=== 5-Way Differential Fuzz Summary ===")
    print(f"Total: {len(tasks)} | Pass: {passed} | Fail: {failed} | Oracle-fail: {oracle_failed} | Time: {elapsed:.1f}s")
    print("\nBy family:")
    for f, c in by_family.items():
        print(f"  {f:14s}: pass={c['pass']:3d}  fail={c['fail']:3d}  oracle_fail={c['oracle_fail']:3d}")
    if by_mode_kind:
        print("\nBy (mode, kind):")
        for (m, k), cnt in sorted(by_mode_kind.items()):
            print(f"  {m:16s} {k:18s}: {cnt}")

    if failures:
        print("\nSample failures (first 15):")
        for fl in failures[:15]:
            print(f"  - {fl['id']} ({fl['status']}): {json.dumps(fl.get('mismatches') or fl.get('oracle_err'))[:260]}")

    if save_dir:
        report = {
            "seed": args.seed,
            "count": len(tasks),
            "elapsed_sec": round(elapsed, 2),
            "passed": passed,
            "failed": failed,
            "oracle_failed": oracle_failed,
            "by_family": by_family,
            "by_mode_kind": {f"{m}:{k}": v for (m, k), v in sorted(by_mode_kind.items())},
            "failures": failures,
        }
        with open(os.path.join(save_dir, "report.json"), "w", encoding="utf-8") as f:
            json.dump(report, f, indent=2)
        print(f"\nSaved full report & reproducers to {save_dir}")

    return 0 if (failed == 0 and oracle_failed == 0) else 1


if __name__ == "__main__":
    raise SystemExit(main())
