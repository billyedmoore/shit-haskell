module Main where
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Int
import Data.Word

main :: IO ()
main = do
  let out = BB.toLazyByteString $ mconcat
        [ BB.stringUtf8 "hello-\x03b1:"
        , BB.intDec (-42)
        , BB.char7 ','
        , BB.wordHex 0xdeadbeef
        , BB.char7 ','
        , BB.word16HexFixed 0x00ab
        , BB.char7 ','
        , BB.integerDec (123456789012345678901234567890 :: Integer)
        , BB.char7 ','
        , BB.doubleDec 1.5
        , BB.char7 ','
        , BB.floatDec (-0.25)
        ]
  putStrLn (BLC.unpack out)
