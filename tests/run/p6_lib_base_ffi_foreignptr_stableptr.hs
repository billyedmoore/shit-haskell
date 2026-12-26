module Main where
import Foreign.ForeignPtr
import Foreign.Marshal.Array (peekArray, pokeArray)
import Foreign.StablePtr
import Foreign.Storable

main :: IO ()
main = do
  fp <- mallocForeignPtrArray 4 :: IO (ForeignPtr Int)
  withForeignPtr fp $ \p -> pokeArray p [11, 22, 33, 44]
  let fp2 = plusForeignPtr fp (sizeOf (0 :: Int)) :: ForeignPtr Int
  ys <- withForeignPtr fp2 (peekArray 3) :: IO [Int]
  print ys
  sp <- newStablePtr ("stable-payload", 123 :: Int)
  let sp2 = castPtrToStablePtr (castStablePtrToPtr sp) :: StablePtr (String, Int)
  v <- deRefStablePtr sp2
  freeStablePtr sp
  print v
