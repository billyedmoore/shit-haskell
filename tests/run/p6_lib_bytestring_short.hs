module Main where
import qualified Data.ByteString as B
import qualified Data.ByteString.Short as BS

main :: IO ()
main = do
  let s1 = BS.toShort (B.pack [10, 20, 30, 40])
      s2 = BS.pack [50, 60]
      s3 = s1 <> s2
  print (BS.null BS.empty, BS.length s3, BS.unpack s3, BS.index s3 4)
  print (B.unpack (BS.fromShort s3))
  print (compare s1 s2, s1 == BS.toShort (B.pack [10, 20, 30, 40]))
