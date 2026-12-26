{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Foreign as TF
import qualified Data.Text.Read as TR
import qualified Data.Text.Unsafe as TU
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import qualified Data.Text.Lazy.Builder.Int as TBI
import qualified Data.Text.Lazy.Builder.RealFloat as TBR
import qualified Data.Text.Lazy.Read as TLR

main :: IO ()
main = do
  -- UTF-8 / UTF-16 / UTF-32 encoding & lenient decoding
  let txt = "Hello, λ-world! 🚀" :: T.Text
      u8  = TE.encodeUtf8 txt
      u16 = TE.encodeUtf16LE txt
      u32 = TE.encodeUtf32BE txt
  print (TE.decodeUtf8' u8 == Right txt)
  print (TE.decodeUtf16LE u16 == txt)
  print (TE.decodeUtf32BE u32 == txt)
  let badBytes = BS.pack [0x61, 0xFF, 0x62]
  print (either (const "err") (const "ok") (TE.decodeUtf8' badBytes))
  print (T.unpack (TE.decodeUtf8Lenient badBytes))

  -- Data.Text.Unsafe
  let TU.Iter c step = TU.iter txt 7
  print (c, step, TU.lengthWord8 txt)

  -- Data.Text.Read & Lazy.Read
  print (TR.signed TR.decimal "-456rest" :: Either String (Int, T.Text))
  print (TR.hexadecimal "deadBEEF!" :: Either String (Int, T.Text))
  print (TR.double "3.25e2x")
  print (TLR.signed TLR.decimal (TL.fromChunks ["-9", "87", "end"]) :: Either String (Int, TL.Text))

  -- Lazy Builder: Int & RealFloat
  let built = TB.toLazyText $
        TB.fromText "n=" <> TBI.decimal (-42 :: Int)
        <> TB.singleton ',' <> TBI.hexadecimal (255 :: Int)
        <> TB.singleton ',' <> TBR.formatRealFloat TBR.Fixed (Just 2) (3.14159 :: Double)
  print (TL.unpack built)

  -- Data.Text.Foreign
  roundTrip <- TF.withCStringLen txt TF.peekCStringLen
  print (roundTrip == txt)
