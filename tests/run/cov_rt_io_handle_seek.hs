module Main where

import System.IO

main :: IO ()
main = do
  -- Note: difftest runs the compiled binary in its own isolated outdir!
  let path = "io_seek_test.tmp"
  withFile path WriteMode $ \h -> do
    hSetBuffering h (BlockBuffering (Just 4))
    hPutStr h "abcdefghij0123456789"
    hFlush h
  withFile path ReadWriteMode $ \h -> do
    sz <- hFileSize h
    hSeek h AbsoluteSeek 5
    p1 <- hTell h
    c1 <- hGetChar h
    hSeek h RelativeSeek 4
    c2 <- hGetChar h
    hSeek h SeekFromEnd (-3)
    rest <- hGetContents h
    print (sz, p1, c1, c2, rest)
