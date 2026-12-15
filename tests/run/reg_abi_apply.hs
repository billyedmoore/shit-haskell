-- Exercises the unified register-argument FUN ABI across arities 1..8:
-- exact indirect calls, under-application (PAP creation + GC), fast PAP saturation
-- for all (held, k) pairs with held+k <= 6 and >= 7, over-application cascades,
-- nested closures with captures (including unboxed Int captures), thunk-returning
-- functions, and exception catching through higher-order calls.
{-# LANGUAGE BangPatterns #-}
import Control.Exception (SomeException, catch, evaluate)

{-# NOINLINE opaque #-}
opaque :: a -> a
opaque x = x

{-# NOINLINE f1 #-}
f1 :: Int -> Int
f1 a = a * 3 + 1

{-# NOINLINE f2 #-}
f2 :: Int -> Int -> Int
f2 a b = a * 10 + b

{-# NOINLINE f3 #-}
f3 :: Int -> Int -> Int -> Int
f3 a b c = a * 100 + b * 10 + c

{-# NOINLINE f4 #-}
f4 :: Int -> Int -> Int -> Int -> Int
f4 a b c d = a * 1000 + b * 100 + c * 10 + d

{-# NOINLINE f5 #-}
f5 :: Int -> Int -> Int -> Int -> Int -> Int
f5 a b c d e = a * 10000 + b * 1000 + c * 100 + d * 10 + e

{-# NOINLINE f6 #-}
f6 :: Int -> Int -> Int -> Int -> Int -> Int -> Int
f6 a b c d e f = a * 100000 + b * 10000 + c * 1000 + d * 100 + e * 10 + f

{-# NOINLINE f7 #-}
f7 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
f7 a b c d e f g = a * 1000000 + b * 100000 + c * 10000 + d * 1000 + e * 100 + f * 10 + g

{-# NOINLINE f8 #-}
f8 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
f8 a b c d e f g h =
  a * 10000000 + b * 1000000 + c * 100000 + d * 10000 + e * 1000 + f * 100 + g * 10 + h

-- Over-application targets: return functions of various arities.
{-# NOINLINE retF1 #-}
retF1 :: Int -> (Int -> Int)
retF1 a = \b -> a * 10 + b

{-# NOINLINE retF2 #-}
retF2 :: Int -> Int -> (Int -> Int -> Int)
retF2 a b = \c d -> a * 1000 + b * 100 + c * 10 + d

{-# NOINLINE retF3 #-}
retF3 :: Int -> (Int -> Int -> Int -> Int -> Int -> Int)
retF3 a = \b c d e f -> a * 100000 + b * 10000 + c * 1000 + d * 100 + e * 10 + f

{-# NOINLINE retF7 #-}
retF7 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> (Int -> Int)
retF7 a b c d e f g = \h -> f8 a b c d e f g h

-- Nested closure capturing both a strict raw Int and boxed values, arity 5 (ParsecT shape).
{-# NOINLINE mkParsec5 #-}
mkParsec5 :: Int -> [Int] -> (Int -> Int -> Int -> Int -> Int -> Int)
mkParsec5 !base xs = \a b c d e -> base + sum xs + f5 a b c d e

-- Thunk returning a function.
{-# NOINLINE lazyFun #-}
lazyFun :: Int -> (Int -> Int -> Int -> Int -> Int -> Int)
lazyFun n =
  let !k = sum [1 .. n]
  in \a b c d e -> k + f5 a b c d e

-- Stress PAP allocation under GC.
{-# NOINLINE papGcStress #-}
papGcStress :: Int -> Int
papGcStress n = go n 0
  where
    go 0 !acc = acc
    go k !acc =
      let p1 = opaque f5 k (k + 1)
          p2 = opaque p1 (k + 2)
          v  = opaque p2 (k + 3) (k + 4)
      in go (k - 1) (acc + (v `mod` 97))

main :: IO ()
main = do
  -- Exact indirect calls 1..8
  print (opaque f1 7)
  print (opaque f2 1 2)
  print (opaque f3 1 2 3)
  print (opaque f4 1 2 3 4)
  print (opaque f5 1 2 3 4 5)
  print (opaque f6 1 2 3 4 5 6)
  print (opaque f7 1 2 3 4 5 6 7)
  print (opaque f8 1 2 3 4 5 6 7 8)

  -- PAP creation + saturation for every (held, k) pair
  print (opaque (opaque f2 1) 2)
  print (opaque (opaque f3 1) 2 3)
  print (opaque (opaque f3 1 2) 3)
  print (opaque (opaque f4 1) 2 3 4)
  print (opaque (opaque f4 1 2) 3 4)
  print (opaque (opaque f4 1 2 3) 4)
  print (opaque (opaque f5 1) 2 3 4 5)
  print (opaque (opaque f5 1 2) 3 4 5)
  print (opaque (opaque f5 1 2 3) 4 5)
  print (opaque (opaque f5 1 2 3 4) 5)
  print (opaque (opaque f6 1) 2 3 4 5 6)
  print (opaque (opaque f6 1 2) 3 4 5 6)
  print (opaque (opaque f6 1 2 3) 4 5 6)
  print (opaque (opaque f6 1 2 3 4) 5 6)
  print (opaque (opaque f6 1 2 3 4 5) 6)
  print (opaque (opaque f7 1 2) 3 4 5 6 7)
  print (opaque (opaque f7 1 2 3 4 5) 6 7)
  print (opaque (opaque f8 1 2 3) 4 5 6 7 8)

  -- Chained PAP (under-app of PAP)
  let p = opaque (opaque (opaque f6 1) 2 3) 4
  print (opaque p 5 6)

  -- Over-application cascades (arity < k for k <= 6 and k > 6, including 6/7 boundary)
  print (opaque retF1 3 4)
  print (opaque retF2 1 2 3 4)
  print (opaque retF3 1 2 3 4 5 6)
  print (opaque retF7 1 2 3 4 5 6 7 8)
  let ret1to7 :: Int -> (Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int)
      ret1to7 a = \b c d e f g h -> f8 a b c d e f g h
  print (opaque ret1to7 1 2 3 4 5 6 7 8)
  let ret7to2 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> (Int -> Int -> Int)
      ret7to2 a b c d e f g = \h i -> f8 a b c d e f g h + i
  print (opaque ret7to2 1 2 3 4 5 6 7 8 9)

  -- Over-application of a PAP
  let opap = opaque retF2 7
  print (opaque opap 8 9 1)

  -- Self-looping arity-3 closure with swapped/invariant parameters
  let swapLoop :: Int -> Int -> Int -> Int
      swapLoop 0 a b = a * 100 + b
      swapLoop n a b = swapLoop (n - 1) b (a + 1)
  print (opaque swapLoop 9 1 2)

  -- Nested closure with captures + raw_free
  let clo = mkParsec5 100 [1, 2, 3, 4]
  print (opaque clo 1 2 3 4 5)

  -- Thunk returning function applied to 5 args
  let thk = lazyFun 10
  print (thk 1 2 3 4 5)

  -- PAP allocation under GC
  print (papGcStress 20000)

  -- Exception handling through higher-order register-arg call
  r <- catch (evaluate (opaque (\x y z -> error "boom" + x + y + z :: Int) 1 2 3))
             (\(_ :: SomeException) -> pure (-42))
  print r
