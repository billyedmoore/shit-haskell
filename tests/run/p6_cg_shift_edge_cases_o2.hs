module Main where
import Data.Bits
import Data.Int
import Data.Word

main :: IO ()
main = do
  let x = -1 :: Int64
      y = 0x8000000000000001 :: Word64
      i = 1 :: Int
  print [shiftL i s | s <- [0, 1, 31, 32, 62, 63, 64, 100]]
  print [shiftR x s | s <- [0, 1, 31, 32, 62, 63, 64, 100]]
  print [shiftR y s | s <- [0, 1, 31, 32, 62, 63, 64, 100]]
  print [shiftL y s | s <- [0, 1, 63, 64, 100]]
  print [rotateL y s | s <- [0, 1, 17, 63, 64, 65, -1, -17]]
  print [rotateR y s | s <- [0, 1, 17, 63, 64, 65, -1, -17]]
  print [shift y s | s <- [-65, -64, -63, -1, 0, 1, 63, 64, 65]]
  print [shift x s | s <- [-65, -64, -63, -1, 0, 1, 63, 64, 65]]
