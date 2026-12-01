{-# LANGUAGE AllowAmbiguousTypes, ScopedTypeVariables, TypeApplications #-}
{-# OPTIONS_GHC -fno-cse -fno-full-laziness #-}
-- A local overloaded *value* (all its parameters are dictionaries) is not turned into a
-- shared thunk by specialisation: each use rebuilds it, as GHC's code does (the counter
-- advances twice), and nothing keeps the long list alive between the two uses.
import Data.IORef
import Data.Proxy
import System.IO.Unsafe
import System.Mem (performGC)

class C a where
  seed :: proxy a -> Int
instance C Bool where
  seed _ = 7

{-# NOINLINE counter #-}
counter :: IORef Int
counter = unsafePerformIO (newIORef 0)

{-# NOINLINE tick #-}
tick :: Int -> Int
tick n = unsafePerformIO (atomicModifyIORef' counter (\i -> (i + 1, i + n)))

{-# NOINLINE numbers #-}
numbers :: Int -> [Int]
numbers n = n : numbers (n + 1)

{-# NOINLINE nth #-}
nth :: Int -> [Int] -> Int
nth n (x:xs)
  | n <= 0 = x
  | otherwise = nth (n - 1) xs
nth _ [] = 0

{-# NOINLINE ticks #-}
ticks :: forall a. C a => Proxy a -> IO ()
ticks _ = do
  print (head (xs @a))
  print (head (xs @a))
  where
    xs :: forall b. C b => [Int]
    xs = case seed (Proxy @b) of
      0 -> 0 : xs @b
      k -> [tick k]

{-# NOINLINE retain #-}
retain :: forall a. C a => Proxy a -> Int -> IO ()
retain _ n = do
  print (nth n (ys @a))
  performGC
  print (nth 0 (ys @a))
  where
    ys :: forall b. C b => [Int]
    ys = case seed (Proxy @b) of
      0 -> 0 : ys @b
      k -> numbers k

main :: IO ()
main = do
  ticks (Proxy @Bool)
  retain (Proxy @Bool) 40000
