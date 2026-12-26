module Main where
import Data.Word
import Foreign.Marshal.Array (peekArray, pokeArray)
import Foreign.Marshal.Pool
import Foreign.Marshal.Utils
import Foreign.Ptr (Ptr)
import Foreign.Storable

main :: IO ()
main = do
  res <- withPool $ \pool -> do
    p1 <- pooledMallocArray pool 4 :: IO (Ptr Int)
    pokeArray p1 [3, 6, 9, 12]
    p2 <- pooledMallocBytes pool 8 :: IO (Ptr Word8)
    fillBytes p2 0x2a 8
    bs <- peekArray 8 p2
    xs <- peekArray 4 p1
    pure (xs, bs)
  print res
  print (fromBool True :: Int, fromBool False :: Int, toBool (0 :: Int), toBool (5 :: Int))
  with (77 :: Int) $ \p -> do
    v <- peek p
    mv <- maybePeek peek p
    print (v, mv)
