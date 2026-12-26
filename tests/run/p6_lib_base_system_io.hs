module Main where
import Control.Exception (bracket, try)
import System.Directory (removeFile)
import System.IO
import System.IO.Error (isDoesNotExistError)

main :: IO ()
main = do
  let path = "p6_sys_io_test.tmp"
  bracket (openFile path WriteMode) hClose $ \h -> do
    hSetEncoding h utf8
    hSetBuffering h (BlockBuffering (Just 64))
    hPutStrLn h "line1-\x03b1\x03b2"
    hPutStrLn h "line2-12345"
    hFlush h
  bracket (openFile path ReadMode) hClose $ \h -> do
    hSetEncoding h utf8
    sz <- hFileSize h
    l1 <- hGetLine h
    pos <- hTell h
    hSeek h AbsoluteSeek 0
    l1Again <- hGetLine h
    l2 <- hGetLine h
    eof <- hIsEOF h
    print (sz > 0, l1 == l1Again, pos > 0, l2, eof)
  removeFile path
  r <- try (openFile "p6_definitely_does_not_exist_xyz.tmp" ReadMode) :: IO (Either IOError Handle)
  print (either isDoesNotExistError (const False) r)
