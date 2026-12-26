{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL

main :: IO ()
main = do
  let built = BB.toLazyByteString
        (BB.word16BE 0x1234 <> BB.word32LE 0x01020304 <> BB.stringUtf8 "ok")
      strict = BL.toStrict built
      parts = BL.split 44 (BL.fromChunks ["ab,cd", ",ef"])
  print (BS.unpack strict, map BL.unpack parts, BL.length built)
