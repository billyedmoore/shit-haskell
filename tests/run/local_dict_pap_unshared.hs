-- A local overloaded function written point-free over a call with real work in its argument
-- (`f = add2 (tick ..)`) is not shared by specialisation: each use ticks, as in GHC (8 9).
{-# LANGUAGE AllowAmbiguousTypes, ScopedTypeVariables, TypeApplications #-}
{-# OPTIONS_GHC -fno-cse -fno-full-laziness #-}
import Data.IORef
import Data.Proxy
import System.IO.Unsafe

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

{-# NOINLINE add2 #-}
add2 :: Int -> Int -> Int
add2 a b = a + b

{-# NOINLINE run #-}
run :: forall a. C a => Proxy a -> IO ()
run _ = do
  print (f @a 1)
  print (f @a 1)
  where
    f :: forall b. C b => Int -> Int
    f = add2 (tick (seed (Proxy @b) + length (take 0 [f @b])))

main :: IO ()
main = run (Proxy @Bool)
