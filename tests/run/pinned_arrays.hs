{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Which byte arrays are pinned (never moved), as GHC reports it: new ones by size and kind, and
-- resized ones, which keep the pinnedness of what they resize when they shrink. And many
-- allocations aligned far beyond their size, which must not use up the address space.
import Control.Monad
import Foreign.Marshal.Alloc (allocaBytesAligned)
import GHC.Exts
import GHC.IO (IO (..))

data MBA = MBA (MutableByteArray# RealWorld)

newU, newP :: Int -> IO MBA
newU (I# n) = IO $ \s -> case newByteArray# n s of (# s1, a #) -> (# s1, MBA a #)
newP (I# n) = IO $ \s -> case newPinnedByteArray# n s of (# s1, a #) -> (# s1, MBA a #)

newA :: Int -> Int -> IO MBA
newA (I# n) (I# al) = IO $ \s -> case newAlignedPinnedByteArray# n al s of (# s1, a #) -> (# s1, MBA a #)

resize :: MBA -> Int -> IO MBA
resize (MBA a) (I# n) = IO $ \s -> case resizeMutableByteArray# a n s of (# s1, b #) -> (# s1, MBA b #)

pinned :: MBA -> Int
pinned (MBA a) = I# (isMutableByteArrayPinned# a)

size :: MBA -> IO Int
size (MBA a) = IO $ \s -> case getSizeofMutableByteArray# a s of (# s1, n #) -> (# s1, I# n #)

report :: String -> IO MBA -> IO ()
report what mk = do
  a <- mk
  n <- size a
  putStrLn (what ++ ": pinned " ++ show (pinned a) ++ ", size " ++ show n)

main :: IO ()
main = do
  report "new 16" (newU 16)
  report "new 16384" (newU 16384)
  report "new pinned 16" (newP 16)
  report "new pinned 16384" (newP 16384)
  report "new aligned 16 to 4096" (newA 16 4096)
  report "pinned 16 grown to 16384" (newP 16 >>= \a -> resize a 16384)
  report "pinned 16 shrunk to 8" (newP 16 >>= \a -> resize a 8)
  report "pinned 16384 shrunk to 8" (newP 16384 >>= \a -> resize a 8)
  report "unpinned 16 grown to 16384" (newU 16 >>= \a -> resize a 16384)
  report "unpinned 16 shrunk to 8" (newU 16 >>= \a -> resize a 8)
  report "unpinned 16384 shrunk to 8" (newU 16384 >>= \a -> resize a 8)
  report "aligned 16 grown to 64" (newA 16 64 >>= \a -> resize a 64)
  -- 80 GiB of alignment in all, more than the heap reserves address space for.
  replicateM_ 80 (allocaBytesAligned 1 (2 ^ (30 :: Int)) (\_ -> pure ()))
  putStrLn "ok"
