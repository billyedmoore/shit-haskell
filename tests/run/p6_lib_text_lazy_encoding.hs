module Main where
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE

main :: IO ()
main = do
  let lt = TL.pack "Chunked-\x03b1\x03b2-\x4e2d\x6587-\x1f680"
      bs = TLE.encodeUtf8 lt
      -- Split UTF-8 bytes mid-codepoint across chunks!
      chunked = BL.fromChunks [B.singleton w | w <- BL.unpack bs]
  print (TLE.decodeUtf8' chunked == Right lt)
  print (TLE.decodeUtf16LE (TLE.encodeUtf16LE lt) == lt)
  print (TLE.decodeUtf16BE (TLE.encodeUtf16BE lt) == lt)
  print (TLE.decodeUtf32BE (TLE.encodeUtf32BE lt) == lt)
