module Main where
import qualified System.OsString as OS

main :: IO ()
main = do
  s1 <- OS.encodeUtf "hello"
  s2 <- OS.encodeUtf "-world-\x03b1"
  let s3 = s1 <> s2
  d <- OS.decodeUtf s3
  print (d, OS.null OS.empty, s1 == s1, s1 /= s2)
