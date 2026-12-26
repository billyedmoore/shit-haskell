{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Short as SBS
import qualified Data.ByteString.Builder as BB
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy.Builder as TB
import Data.Int (Int16, Int64)
import Data.Word (Word32)

main :: IO ()
main = do
  -- ByteString Builder endianness & ShortByteString
  let built = BB.toLazyByteString $
        BB.int16BE (-1234 :: Int16) <>
        BB.word32LE (0x12345678 :: Word32) <>
        BB.int64BE (9876543210 :: Int64) <>
        BB.byteStringHex "AB"
      strictB = LBS.toStrict built
      shortB = SBS.toShort strictB
  print (BS.unpack strictB, SBS.length shortB, SBS.fromShort shortB == strictB)
  -- Text UTF-8, UTF-16LE/BE, UTF-32LE/BE roundtrips + case folding + Builder
  let sample = "Hello, caf\x00e9 \x03bb \x1f680 \x00df" :: T.Text
  print (TE.decodeUtf8 (TE.encodeUtf8 sample) == sample)
  print (TE.decodeUtf16LE (TE.encodeUtf16LE sample) == sample)
  print (TE.decodeUtf16BE (TE.encodeUtf16BE sample) == sample)
  print (TE.decodeUtf32LE (TE.encodeUtf32LE sample) == sample)
  print (TE.decodeUtf32BE (TE.encodeUtf32BE sample) == sample)
  print (T.toCaseFold "Stra\x00dfe", T.toTitle "hello world", T.splitOn "," "a,b,,c")
  let tb = TB.toLazyText (TB.fromText "num=" <> TB.fromString (show (42 :: Int)) <> TB.singleton '!')
  print (TL.length tb, TL.toStrict tb)
