module Main where
import Control.Exception (bracket)
import System.Directory (removeFile)
import System.IO

main :: IO ()
main = do
  bracket
    (openBinaryTempFile "/tmp" "hsc_seek_test.bin")
    (\(path, h) -> hClose h >> removeFile path)
    (\(_, h) -> do
      hPutStr h "0123456789ABCDEF"
      hFlush h
      sz <- hFileSize h
      hSeek h AbsoluteSeek 4
      p1 <- hTell h
      c1 <- hGetChar h
      hSeek h RelativeSeek 5
      c2 <- hGetChar h
      hSeek h SeekFromEnd (-2)
      c3 <- hGetChar h
      print (sz, p1, c1, c2, c3)
    )
