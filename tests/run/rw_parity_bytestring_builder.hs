{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBC
import Data.Word (Word8, Word32)

main :: IO ()
main = do
  let chunked = LBS.fromChunks ["abc", "", "defg", "hij"]
  print (LBS.length chunked, length (LBS.toChunks chunked), LBS.splitAt 5 chunked)
  print (LBC.span (< 'f') chunked)
  print (LBC.group "aaabbcdddd")
  print (LBS.foldlChunks (\acc c -> acc + BS.length c) 0 chunked)
  print (LBS.take 11 (LBS.cycle "xyz"))

  let b =
        BB.stringUtf8 "hex="
          <> BB.word8HexFixed (0x0A :: Word8)
          <> BB.charUtf8 ':'
          <> BB.word32HexFixed (0x0012ABCD :: Word32)
          <> BB.stringUtf8 " dec="
          <> BB.intDec (-42)
          <> BB.charUtf8 ','
          <> BB.integerDec (123456789012345678901234567890 :: Integer)
          <> BB.stringUtf8 " flt="
          <> BB.floatDec 1.5
          <> BB.charUtf8 ','
          <> BB.doubleDec (-0.25)
          <> BB.stringUtf8 " utf8="
          <> BB.stringUtf8 "caf\x00e9-\x03bb"
          <> BB.byteString "!"
          <> BB.lazyByteString (LBS.take 3 chunked)
      out = BB.toLazyByteString b
  print (LBS.length out)
  print out
