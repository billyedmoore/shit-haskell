{-# LANGUAGE MagicHash #-}
module Main where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Builder.Prim as BP
import qualified Data.ByteString.Internal as BI
import Data.Int (Int8, Int16, Int32, Int64)
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Char (toUpper)

main :: IO ()
main = do
  -- pack / unpack / concat
  let s0 = BC.pack ""
      s1 = BC.pack "a"
      s2 = BC.pack "Hello, World! 0123456789"
      longStr = take 5000 (cycle "abcXYZ0123\t \n")
      sLong = BC.pack longStr
      bLong = B.pack (map (fromIntegral . fromEnum) longStr)
  print (B.null s0, B.length s1, B.length s2, sLong == bLong, BC.unpack sLong == longStr)
  print (B.unpack (B.pack []) == [], B.unpack (B.pack [0,1,127,128,255]) == [0,1,127,128,255])
  -- lazy pack (exercises packUptoLenChars / packUptoLenBytes across chunk boundaries)
  let lzChars = BLC.pack longStr
      lzBytes = BL.pack (map (fromIntegral . fromEnum) longStr)
  print (BL.toStrict lzChars == sLong, BL.toStrict lzBytes == bLong)
  print (B.concat [s0, s1, s0, s2, s0] == BC.pack "aHello, World! 0123456789")
  print (B.concat [] == B.empty, B.concat [s0, s0] == B.empty)

  -- map / filter / foldl' / foldr' / any / all / span / break / elemIndex / findIndex / findIndexEnd
  print (BC.map toUpper s2)
  print (B.map (+1) B.empty == B.empty)
  print (BC.filter (\c -> c >= 'A' && c <= 'Z') s2)
  print (B.filter (> 200) s2 == B.empty)
  print (B.foldl' (\acc w -> acc * 31 + fromIntegral w) (0 :: Int) s2)
  print (B.foldr' (\w acc -> acc * 31 + fromIntegral w) (0 :: Int) s2)
  print (B.any (== 33) s2, B.any (== 255) s2, B.any (== 0) B.empty)
  print (B.all (< 128) s2, B.all (> 50) s2, B.all (== 0) B.empty)
  print (BC.span (/= ',') s2, BC.break (== '!') s2)
  print (B.span (== 1) B.empty, B.break (== 1) B.empty)
  print (B.elemIndex 87 s2, B.elemIndex 255 s2, B.elemIndex 0 B.empty)
  print (B.findIndex (== 48) s2, B.findIndex (== 255) s2)
  print (B.findIndexEnd (== 108) s2, B.findIndexEnd (== 255) s2, B.findIndexEnd (== 0) B.empty)

  -- Char8 space/strip/words/lines + Pure helpers
  let ws = BC.pack "  \t\n  hello   world\r\nfoo\tbar  "
  print (BC.strip ws, BC.words ws, BC.lines (BC.pack "a\nb\nc\n"))
  print (B.reverse s2, B.reverse B.empty)
  print (B.intersperse 45 (BC.pack "abcd"), B.intersperse 45 s0, B.intersperse 45 s1)
  print (B.count 108 s2, B.count 0 B.empty)
  print (B.maximum s2, B.minimum s2)
  print (B.isValidUtf8 s2, B.isValidUtf8 (B.pack [0xC3, 0xA9, 0xE2, 0x82, 0xAC, 0xF0, 0x9F, 0x98, 0x80]))
  print (B.isValidUtf8 (B.pack [0xFF]), B.isValidUtf8 (B.pack [0xC0, 0xAF]), B.isValidUtf8 (B.pack [0xED, 0xA0, 0x80]))

  -- Builder Prim: numbers, hex, char7/char8/charUtf8, cstring, primMap*
  let bld = mconcat
        [ BB.intDec 0, BB.char7 ',', BB.intDec 42, BB.char7 ',', BB.intDec (-123456), BB.char7 ','
        , BB.intDec minBound, BB.char7 ',', BB.intDec maxBound, BB.char7 '|'
        , BB.int8Dec (minBound :: Int8), BB.char7 ',', BB.int8Dec (maxBound :: Int8), BB.char7 '|'
        , BB.int16Dec (minBound :: Int16), BB.char7 ',', BB.int32Dec (minBound :: Int32), BB.char7 ','
        , BB.int64Dec (minBound :: Int64), BB.char7 ',', BB.int64Dec (maxBound :: Int64), BB.char7 '|'
        , BB.wordDec 0, BB.char7 ',', BB.wordDec maxBound, BB.char7 '|'
        , BB.word8Dec (maxBound :: Word8), BB.char7 ',', BB.word16Dec (maxBound :: Word16), BB.char7 ','
        , BB.word32Dec (maxBound :: Word32), BB.char7 ',', BB.word64Dec (maxBound :: Word64), BB.char7 '|'
        , BB.wordHex 0, BB.char7 ',', BB.wordHex 0xdeadbeef, BB.char7 ','
        , BB.word8HexFixed 0x05, BB.char7 ',', BB.word8HexFixed 0xab, BB.char7 '|'
        , BB.word8 65, BB.char8 'Z', BB.charUtf8 'é', BB.charUtf8 '€', BB.charUtf8 '😀', BB.char7 '|'
        , BB.stringUtf8 (take 400 (cycle "aé€😀"))
        , BP.cstring "hello-cstr"#
        , BP.cstringUtf8 "utf8\0null"#
        , BP.primMapByteStringBounded (BP.condB (== 97) (BP.liftFixedToBounded ((\_ -> (65, 65)) BP.>$< BP.word8 BP.>*< BP.word8)) (BP.liftFixedToBounded BP.word8)) (BC.pack "abacada")
        ]
  let out = BL.toStrict (BB.toLazyByteString bld)
  print (B.length out)
  print (B.take 260 out)
  print (B.drop (B.length out - 40) out)
