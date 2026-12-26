module Main where
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL

main :: IO ()
main = do
  let s = BS8.pack "alpha,beta,gamma"
      parts = BS8.split ',' s
      built = B.toLazyByteString (B.stringUtf8 "n=" <> B.intDec (-42) <> B.char7 ':' <> B.word16HexFixed 0x0abc)
      strictBuilt = BL.toStrict built
  print (BS.length s, parts)
  print (BS8.unpack strictBuilt, BL.length built)
