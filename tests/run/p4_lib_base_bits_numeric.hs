module Main where

import Data.Bits
import Data.Word (Word32)
import Numeric

main :: IO ()
main = do
  let w = 0x12345678 :: Word32
      ops =
        ( shiftL w 4
        , shiftR w 8
        , rotateL w 8
        , rotateR w 4
        , popCount w
        , countLeadingZeros w
        , countTrailingZeros w
        , testBit (setBit (0 :: Word32) 5) 5
        , clearBit (7 :: Word32) 1
        , complementBit (5 :: Word32) 0
        )
      fmt = (showHex (255 :: Int) "", showOct (64 :: Int) "", readHex "1a" :: [(Int, String)], showFFloat (Just 3) (1.25 :: Double) "")
  print (ops, fmt)
