{-# LANGUAGE TemplateHaskell, QuasiQuotes, BangPatterns, ScopedTypeVariables, ViewPatterns #-}
-- Pattern splices ($(e), $x) and pattern quasi-quotations in case, clauses, lambdas,
-- let/where, do, top-level bindings, nested patterns, and inside quotes.
module Main where

import PatSplices

-- Top-level pattern splice binding
$(pairPat) = (11 :: Int, 31 :: Int)

-- Top-level pattern quasi-quotation binding
[tupQQ| qx, qy |] = (5 :: Int, 6 :: Int)

-- Function clause with pattern splices (both $(...) and bare $var)
fromMaybeOr :: Int -> Maybe Int -> Int
fromMaybeOr _ $(justXPat) = x
fromMaybeOr d Nothing     = d

isZero :: Int -> Bool
isZero $litZeroPat = True
isZero _           = False

-- Nested inside constructor / list / as / bang / lazy / infix patterns
matchCons :: [Int] -> Int
matchCons ($litZeroPat : xs) = length xs
matchCons _                  = -1

matchBang :: (Int, Int) -> Int
matchBang !($pairPat) = a + b

matchLazy :: (Int, Int) -> Int
matchLazy ~($pairPat) = 99 + a - a

matchAs :: (Int, Int) -> ((Int, Int), Int)
matchAs w@($pairPat) = (w, a + b)

-- Lambda with pattern splice (both \ $(...) and \$var)
lamPair1 :: (Int, Int) -> Int
lamPair1 = \ $(pairPat) -> a - b

lamPair2 :: (Int, Int) -> Int
lamPair2 = \ $pairPat -> a + b

-- Where clause with pattern splice
useWhere :: (Int, Int) -> Int
useWhere t = a * 10 + b
  where $(pairPat) = t

main :: IO ()
main = do
  print (a, b)
  print (qx, qy)
  print (fromMaybeOr 99 (Just 7), fromMaybeOr 99 Nothing)
  print (isZero 0, isZero 5)
  print (matchCons [0, 1, 2], matchCons [1, 2])
  print (matchBang (3, 4))
  print (matchLazy (1, 2))
  print (matchAs (2, 8))
  print (lamPair1 (10, 3), lamPair2 (10, 3))
  print (useWhere (4, 2))
  -- Case expression with pattern splices
  print $ case [10, 20 :: Int] of
    $(listTwoPat) -> h1 + h2
    _             -> 0
  print $ case ("ignored", 77 :: Int) of
    $wildPairPat -> v
  print $ case (3 :: Int, 4 :: Int) of
    $asPatHelper -> (whole, p + q)
  print $ case (Just (55 :: Int), "x") of
    $nestedQuotePat -> inner
    _               -> 0
  -- Let binding with pattern splice
  let $(pairPat) = (100 :: Int, 23 :: Int)
  print (a + b)
  -- Do binding with pattern splice
  $(pairPat) <- pure (8 :: Int, 9 :: Int)
  print (a * b)
  -- Pattern quasi-quotation in case and lambda
  print $ case (1 :: Int, 2 :: Int, 3 :: Int) of
    [tupQQ| u, v, w |] -> u + v + w
  print ((\[tupQQ| m, n |] -> m * n) (6 :: Int, 7 :: Int))
  -- Pattern splice inside an expression quote
  print ($(nestedInExp) (4 :: Int, 5 :: Int))
