module Main where
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE

main :: IO ()
main = do
  let t = T.pack "ASCII-\x00e9-\x03b1-\x4e2d-\x1f600"
  print (TE.decodeUtf8' (TE.encodeUtf8 t) == Right t)
  print (TE.decodeUtf16LE (TE.encodeUtf16LE t) == t)
  print (TE.decodeUtf16BE (TE.encodeUtf16BE t) == t)
  print (TE.decodeUtf32LE (TE.encodeUtf32LE t) == t)
  print (TE.decodeUtf32BE (TE.encodeUtf32BE t) == t)
  let bad = B.pack [0x61, 0xff, 0xfe, 0x62]
  print (either (const "ERR") (const "OK") (TE.decodeUtf8' bad))
  print (TE.decodeUtf8Lenient bad)
  print (TE.decodeUtf8With TEE.ignore bad)
