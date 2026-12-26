module Main where
import Numeric

main :: IO ()
main = do
  print (showHex (255 :: Int) "", showOct (255 :: Int) "", showBin (42 :: Int) "")
  print (readHex "ff" :: [(Int, String)], readOct "377" :: [(Int, String)], readBin "101010" :: [(Int, String)])
  print (readDec "12345rest" :: [(Int, String)])
  print (showFFloat (Just 3) (3.14159 :: Double) "")
  print (showEFloat (Just 2) (1234.5 :: Double) "")
  print (showGFloat (Just 4) (0.0012345 :: Double) "")
  print (showHFloat (1.5 :: Double) "")
  print (readFloat "12.5e-1" :: [(Double, String)])
  print (showSigned showInt 0 (-42 :: Int) "")
