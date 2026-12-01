-- Top-level constants (CAFs) stay while code that can still run refers to them, however that
-- code is reached; each CAF here counts its evaluations, so one recomputed after a collection
-- wrongly dropped it shows in the totals.
import Control.Exception
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performMajorGC)

{-# NOINLINE evals #-}
evals :: IORef Int
evals = unsafePerformIO (newIORef 0)

{-# NOINLINE note #-}
note :: Int -> a -> a
note k x = unsafePerformIO (atomicModifyIORef' evals (\n -> (n + k, ())) >> return x)

{-# NOINLINE counter #-}
counter :: IORef Int
counter = unsafePerformIO (newIORef 100)

{-# NOINLINE bump #-}
bump :: IO Int
bump = atomicModifyIORef' counter (\n -> (n + 1, n + 1))

-- Reached only through another CAF's value (a list of thunks whose code mentions it).
inner :: Int
inner = note 1 (length (replicate 1000 'x'))

outer :: [Int]
outer = note 10 (map (+ inner) [1 .. 5])

-- Reached only through a thunk built by a function.
viaThunk :: Int
viaThunk = note 100 (sum [1 .. 1000])

{-# NOINLINE mkThunk #-}
mkThunk :: Int -> [Int]
mkThunk n = map (\x -> x * viaThunk) [n .. n + 3]

-- Reached only through a partial application of a function whose code mentions it.
viaPap :: Int
viaPap = note 1000 (product [1 .. 10])

{-# NOINLINE add3 #-}
add3 :: Int -> Int -> Int -> Int
add3 a b c = a + b + c + viaPap

-- Reached only through an exception handler on the stack.
viaHandler :: String
viaHandler = note 10000 (concat (replicate 3 "handled"))

-- Reached through a selector thunk's field (a pair whose second half mentions it).
viaSelector :: Int
viaSelector = note 100000 (length (show (2 ^ (100 :: Int) :: Integer)))

{-# NOINLINE pairOf #-}
pairOf :: Int -> (Int, Int)
pairOf n = (n, n + viaSelector)

-- Reached through a function global's code only.
viaFunction :: Int
viaFunction = note 1000000 (maximum [3, 1, 4, 1, 5, 9, 2, 6])

{-# NOINLINE useViaFunction #-}
useViaFunction :: Int -> Int
useViaFunction n = n * viaFunction

-- Reached through a stack frame only: the code after a call that collects.
viaFrame :: Int
viaFrame = note 10000000 (length (words "a b c d e f g"))

{-# NOINLINE collecting #-}
collecting :: Int -> Int
collecting n = unsafePerformIO (performMajorGC >> return (n + 1))

{-# NOINLINE afterCall #-}
afterCall :: Int -> Int
afterCall n = let r = collecting n in r `seq` (r + viaFrame)

-- Big and used once, early: dropped after (no result depends on whether it is).
{-# NOINLINE myCycle #-}
myCycle :: String -> String
myCycle xs = xs ++ myCycle xs

big :: String
big = myCycle "ab"

{-# NOINLINE pick #-}
pick :: Int -> Char
pick n = big !! n

main :: IO ()
main = do
  print (pick 200000, pick 199999)
  -- Each CAF is evaluated, then only something that can still run refers to it.
  print (take 2 outer)
  let t = mkThunk 3
  print (viaThunk > 0)
  let p = add3 1
  print (viaPap > 0)
  print (viaSelector, viaFunction, viaFrame)
  let s = snd (pairOf 7)
  performMajorGC
  print (drop 2 outer)
  print t
  print (p 2 3)
  performMajorGC
  r <- try (evaluate (1 `div` (0 :: Int)))
  case r of
    Left e -> handle (\(ErrorCall m) -> putStrLn (m ++ " " ++ viaHandler ++ " " ++ show (e :: ArithException))) $ do
      _ <- evaluate (length viaHandler)
      performMajorGC
      throwIO (ErrorCall "caught")
    Right v -> print v
  performMajorGC
  print s
  print (useViaFunction 2)
  print (afterCall 5)
  a <- bump
  performMajorGC
  b <- bump
  print (a, b)
  n <- readIORef evals
  print n
