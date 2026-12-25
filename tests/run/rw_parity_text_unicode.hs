{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE

main :: IO ()
main = do
  let sample = "ASCII|caf\x00e9|\x03bb\x03c0|\x65e5\x672c\x8a9e|\x1f680" :: T.Text
      utf8Bytes = TE.encodeUtf8 sample
  print (T.length sample, BS.length utf8Bytes)
  print (TE.decodeUtf8' utf8Bytes == Right sample)

  let lazySample = TL.fromChunks [T.take 8 sample, T.drop 8 sample]
      lazyUtf8 = TLE.encodeUtf8 lazySample
  print (TL.length lazySample, LBS.length lazyUtf8, TLE.decodeUtf8' lazyUtf8 == Right lazySample)
  print (TL.toCaseFold "Stra\x00dfe CAF\x00c9")
  print (TL.stripPrefix "ASCII|" lazySample, TL.stripSuffix "\x1f680" lazySample)
  print (TL.intersperse '-' "a\x03bb\x65e5")
  print (TL.chunksOf 4 (TL.reverse "1234567890"))

  -- Invalid UTF-8 bytes
  let bad = BS.pack [0x61, 0xff, 0x62]
      badLazy = LBS.fromStrict bad
  print (either (const "err") (const "ok") (TE.decodeUtf8' bad))
  print (either (const "err") (const "ok") (TLE.decodeUtf8' badLazy))
  print (T.unpack (TE.decodeUtf8With lenientDecode bad))
  print (TL.unpack (TLE.decodeUtf8With lenientDecode badLazy))
