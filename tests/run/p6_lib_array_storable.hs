module Main where
import Data.Array.Storable
import Foreign.Storable (peekElemOff)

main :: IO ()
main = do
  sa <- newListArray (0 :: Int, 3) [10, 20, 30, 40 :: Int] :: IO (StorableArray Int Int)
  writeArray sa 2 99
  es <- getElems sa
  pVal <- withStorableArray sa (\ptr -> peekElemOff ptr 2)
  print (es, pVal)
