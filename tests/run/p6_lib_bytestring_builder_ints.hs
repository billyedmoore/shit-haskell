module Main where
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Int
import Data.Word

main :: IO ()
main = do
  let out = BB.toLazyByteString $ mconcat
        [ BB.word8 0xab
        , BB.word16BE 0x1234
        , BB.word16LE 0x1234
        , BB.word32BE 0x01020304
        , BB.word32LE 0x01020304
        , BB.word64BE 0x0102030405060708
        , BB.word64LE 0x0102030405060708
        , BB.int16BE (-2)
        , BB.int32LE (-100000)
        , BB.int64BE (-1)
        ]
  print (BL.length out, BL.unpack out)
