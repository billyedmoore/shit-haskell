{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Short as BSS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import qualified Data.Text.Lazy.Builder.Int as TBI

-- Covers strict/lazy/short ByteString, ByteString.Builder, strict/lazy Text,
-- Text.Lazy.Builder, UTF-8/UTF-16LE encoding/decoding, invalid UTF-8 handling,
-- and Unicode case folding.

main :: IO ()
main = do
  -- ByteString strict, lazy, short, Builder
  let built = BSB.toLazyByteString
        (BSB.stringUtf8 "val=" <> BSB.intDec (-42) <> BSB.char7 ':' <> BSB.word16HexFixed 0x0aF3)
      strict = BSL.toStrict built
      short  = BSS.toShort strict
  print (BS.length strict, BSS.length short, strict == BSS.fromShort short)
  print (BS.unpack (BS.take 8 strict))

  -- Text strict, lazy, Builder, search/replace
  let tBuilt = TB.toLazyText (TB.fromText "λ=" <> TBI.decimal (12345 :: Int) <> TB.fromString " café")
      tStrict = TL.toStrict tBuilt
  print (T.length tStrict, T.splitOn "=" tStrict, T.replace "café" "thé" tStrict)
  print (T.toCaseFold "Straße", T.toTitle "hello world")

  -- UTF-8 & UTF-16LE roundtrip + invalid UTF-8 error handling
  let utf8Bytes = TE.encodeUtf8 tStrict
      utf16Bytes = TE.encodeUtf16LE tStrict
  print (TE.decodeUtf8' utf8Bytes == Right tStrict)
  print (TE.decodeUtf16LE utf16Bytes == tStrict)
  let badUtf8 = BS.pack [0x61, 0xFF, 0x62]
  print (case TE.decodeUtf8' badUtf8 of Left _ -> "err"; Right _ -> "ok")
  print (TE.decodeUtf8With TEE.lenientDecode badUtf8)
