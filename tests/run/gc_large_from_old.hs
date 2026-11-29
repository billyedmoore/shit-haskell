{-# LANGUAGE MagicHash, UnboxedTuples, UnliftedNewtypes #-}
-- Large arrays (which the collector never copies) referred to only from old objects: a mutable
-- variable, an array and a thunk made long before, written or updated to point at a fresh large
-- array, and read back after many collections. The old object holds the large array itself (an
-- unlifted `MutableArray#`/`Array#`), not a box around it.
import GHC.Exts
import GHC.IO (IO (..))
import Data.IORef
import Control.Monad

data MArr = MArr (MutableArray# RealWorld Int)
data Var = Var (MutVar# RealWorld (MutableArray# RealWorld Int))
data Holder = Holder (MutableArray# RealWorld (MutableArray# RealWorld Int))

newBig :: Int -> IO MArr
newBig k = IO $ \s -> case newArray# 5000# (0 :: Int) s of
  (# s1, a #) -> case writeArray# a 4999# k s1 of
    s2 -> (# s2, MArr a #)

newVar :: IO Var
newVar = IO $ \s -> case newArray# 1# (0 :: Int) s of
  (# s1, a #) -> case newMutVar# a s1 of (# s2, v #) -> (# s2, Var v #)

setVar :: Var -> MArr -> IO ()
setVar (Var v) (MArr a) = IO $ \s -> (# writeMutVar# v a s, () #)

readVar :: Var -> IO Int
readVar (Var v) = IO $ \s -> case readMutVar# v s of
  (# s1, a #) -> case readArray# a 4999# s1 of (# s2, x #) -> (# s2, x + I# (sizeofMutableArray# a) #)

newHolder :: IO Holder
newHolder = IO $ \s -> case newArray# 1# (0 :: Int) s of
  (# s1, d #) -> case newArray# 4# d s1 of (# s2, h #) -> (# s2, Holder h #)

setHolder :: Holder -> Int -> MArr -> IO ()
setHolder (Holder h) (I# i) (MArr a) = IO $ \s -> (# writeArray# h i a s, () #)

readHolder :: Holder -> Int -> IO Int
readHolder (Holder h) (I# i) = IO $ \s -> case readArray# h i s of
  (# s1, a #) -> case readArray# a 4999# s1 of (# s2, x #) -> (# s2, x #)

-- Allocation enough for many collections, kept short-lived.
churn :: Int -> IO ()
churn n = do
  r <- newIORef (0 :: Int)
  forM_ [1 .. n] $ \i -> modifyIORef' r (+ length (show (i * i)))
  readIORef r >>= \x -> when (x < 0) (print x)

main :: IO ()
main = do
  var <- newVar
  holder <- newHolder
  thunkRef <- newIORef (0 :: Int)
  let lazyBig = unsafeBig 77
  writeIORef thunkRef 1
  churn 300000
  -- The old objects now get the fresh large arrays, and only they refer to them.
  newBig 11 >>= setVar var
  forM_ [0 .. 3] $ \i -> newBig (20 + i) >>= setHolder holder i
  churn 300000
  -- A thunk made long ago, evaluated (updated) to a value holding a fresh large array.
  lazyBig `seq` churn 300000
  readVar var >>= print
  mapM (readHolder holder) [0 .. 3] >>= print
  case lazyBig of MArr a -> IO (\s -> case readArray# a 4999# s of (# s1, x #) -> (# s1, x #)) >>= print
  -- Again, with the arrays replaced while more garbage is made.
  forM_ [1 .. 20 :: Int] $ \k -> do
    newBig (100 + k) >>= setVar var
    newBig (200 + k) >>= setHolder holder (k `mod` 4)
    churn 20000
  readVar var >>= print
  mapM (readHolder holder) [0 .. 3] >>= print

unsafeBig :: Int -> MArr
unsafeBig k = case runRW# (\s -> case newBig k of IO f -> f s) of (# _, m #) -> m
{-# NOINLINE unsafeBig #-}
