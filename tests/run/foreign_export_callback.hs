{-# LANGUAGE ForeignFunctionInterface #-}
-- C code calling back into Haskell through `foreign export` (hslua's hslua_callhsfun).
import Data.IORef
import Foreign.C.Types
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr
import System.IO.Unsafe (unsafePerformIO)

counter :: IORef Int
counter = unsafePerformIO (newIORef 0)
{-# NOINLINE counter #-}

square :: CInt -> CInt
square x = x * x

scale :: Double -> Int -> IO Double
scale x k = do
  modifyIORef counter (+ 1)
  pure (x * fromIntegral k)

logIt :: Int -> IO ()
logIt i = putStrLn ("callback " ++ show i)

deep :: Int -> IO Int
deep 0 = pure 0
deep n = (+ 1) <$> c_deep (n - 1)

advance :: Ptr () -> Int -> Ptr ()
advance = plusPtr

isEven :: Int -> Bool
isEven = even

foreign export ccall "hs_square" square :: CInt -> CInt
foreign export ccall scale :: Double -> Int -> IO Double
foreign export ccall "hs_log" logIt :: Int -> IO ()
foreign export ccall "hs_deep" deep :: Int -> IO Int
foreign export ccall "hs_advance" advance :: Ptr () -> Int -> Ptr ()
foreign export ccall "hs_is_even" isEven :: Int -> Bool

foreign import ccall "c_sum_squares" c_sum_squares :: CInt -> IO CInt
foreign import ccall "c_scale_twice" c_scale_twice :: Double -> IO Double
foreign import ccall "c_log_each" c_log_each :: Int -> IO ()
foreign import ccall "c_deep" c_deep :: Int -> IO Int
foreign import ccall "c_advance_diff" c_advance_diff :: Ptr () -> IO Int
foreign import ccall "c_count_even" c_count_even :: Int -> IO CInt

main :: IO ()
main = do
  c_sum_squares 10 >>= print
  c_scale_twice 1.5 >>= print
  readIORef counter >>= print
  c_log_each 3
  c_deep 50 >>= print
  allocaBytes 16 $ \p -> c_advance_diff p >>= print
  c_count_even 9 >>= print
