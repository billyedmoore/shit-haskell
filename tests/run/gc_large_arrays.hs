-- Large boxed arrays (kept in place by the collector, never copied) across many collections:
-- one that lives long and is written with young values (the write barrier must remember it),
-- many short-lived ones (freed by minor collections), copies and freezes of large arrays, and
-- large arrays holding other large arrays.
import Control.Monad
import Data.Array
import Data.Array.IO
import Data.IORef

main :: IO ()
main = do
  -- A long-lived large array, written with fresh boxed values while garbage is made.
  big <- newArray (0, 99999) 0 :: IO (IOArray Int Integer)
  forM_ [0 .. 99999] $ \i -> do
    writeArray big i (fromIntegral i * 3 + 1)
    when (i `mod` 1000 == 0) $ do
      let junk = sum [1 .. fromIntegral i `mod` 500 :: Integer]
      junk `seq` return ()
  s <- foldM (\acc i -> (acc +) <$> readArray big i) 0 [0 .. 99999]
  print s
  -- Many short-lived large arrays.
  total <- newIORef (0 :: Int)
  forM_ [1 .. 300 :: Int] $ \k -> do
    a <- newArray (0, 20000) k :: IO (IOArray Int Int)
    writeArray a (k * 7) (k * 2)
    v <- readArray a (k * 7)
    w <- readArray a 0
    modifyIORef' total (+ (v + w))
  readIORef total >>= print
  -- Pure large arrays: built, mapped, frozen copies, nested.
  let arrs = [listArray (0, 5000) [j * k | j <- [0 .. 5000]] | k <- [1 .. 40 :: Int]] :: [Array Int Int]
      nested = listArray (0, 39) arrs :: Array Int (Array Int Int)
  print (sum [nested ! k ! 5000 | k <- [0 .. 39]])
  frozen <- freeze big :: IO (Array Int Integer)
  writeArray big 5 0
  print (frozen ! 5, frozen ! 99999)
  -- Keep `big` alive to the end, and check it after the collections above.
  readArray big 99998 >>= print
