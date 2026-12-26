{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Lazy.Char8 as LC8
import qualified Data.ByteString.Unsafe as BSU
import qualified Data.ByteString.Short as BSS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Builder.Extra as BE
import qualified Data.ByteString.Builder.Prim as BP
import Data.Int (Int32)
import Data.Word (Word8, Word32)

main :: IO ()
main = do
  -- Char8 readInt / readInteger / lazy readInt
  print (C8.readInt "-12345abc")
  print (C8.readInteger "999999999999999999999999999999xyz")
  print (LC8.readInt (BSL.fromChunks ["42", "99!"]))
  print (LC8.readInteger (BSL.fromChunks ["-100", "000rest"]))

  -- ByteString.Unsafe
  let bs = C8.pack "abcdef"
  print (BSU.unsafeHead bs, BSU.unsafeLast bs, BSU.unsafeIndex bs 3)
  print (BSU.unsafeTake 3 bs, BSU.unsafeDrop 2 bs, BSU.unsafeTail bs, BSU.unsafeInit bs)
  bsCopy <- BSU.unsafeUseAsCStringLen bs BS.packCStringLen
  print (bsCopy == bs)

  -- ShortByteString
  let sbs = BSS.toShort bs
  print (BSS.length sbs, BSS.index sbs 4, BSS.fromShort sbs == bs)

  -- Builder, Builder.Extra, Builder.Prim
  let built = B.toLazyByteString $
        B.intDec (-77) <> B.charUtf8 ':' <> B.word32HexFixed (0x00ab12cd :: Word32)
        <> B.charUtf8 ':' <> B.int32BE (0x01020304 :: Int32)
        <> B.charUtf8 ':' <> BP.primMapListFixed BP.word8HexFixed ([0xde, 0xad, 0xbe, 0xef] :: [Word8])
  print (BS.unpack (BSL.toStrict built))
  let smallBuf = BE.toLazyByteStringWith (BE.safeStrategy 16 16) BSL.empty (B.byteString (C8.replicate 40 'z'))
  print (BSL.length smallBuf, BSL.take 5 smallBuf)
