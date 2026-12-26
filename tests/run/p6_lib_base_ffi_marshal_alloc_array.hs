module Main where
import Foreign.Marshal.Alloc
import Foreign.Marshal.Array
import Foreign.Ptr (Ptr)
import Foreign.Storable

main :: IO ()
main = do
  withArrayLen [10, 20, 30, 40 :: Int] $ \len ptr -> do
    xs <- peekArray len ptr
    pokeElemOff ptr 2 99
    ys <- peekArray len ptr
    let ptr2 = advancePtr ptr 1
    zs <- peekArray (len - 1) ptr2
    print (len, xs, ys, zs)
  p <- callocArray 4 :: IO (Ptr Int)
  z0 <- peekArray 4 p
  pokeArray p [1, 2, 3, 4]
  p2 <- reallocBytes p (8 * sizeOf (0 :: Int))
  pokeArray (advancePtr p2 4) [5, 6, 7, 8]
  all8 <- peekArray 8 p2
  free p2
  print (z0, all8)
