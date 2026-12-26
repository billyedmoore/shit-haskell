module Main where
import Foreign.C.String (peekCString, peekCStringLen, withCString, withCStringLen)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (advancePtr, peekArray, pokeArray, withArray)
import Foreign.Storable (peek, poke)

main :: IO ()
main = do
  s1 <- withCString "hello ffi" peekCString
  putStrLn s1
  s2 <- withCStringLen "abc\0def" peekCStringLen
  print (length s2, s2)
  xs <- withArray ([10, 20, 30, 40] :: [Int]) $ \p -> do
    poke (advancePtr p 2) 300
    a <- peekArray 4 p
    pokeArray (advancePtr p 1) [200, 301]
    b <- peekArray 4 p
    pure (a, b)
  print xs
  v <- alloca $ \p -> do
    poke p (123456789 :: Int)
    peek p
  print v
