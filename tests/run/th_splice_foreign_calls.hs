{-# LANGUAGE TemplateHaskell #-}
-- Splices that call the packages' C code (text's cbits, a CApi constant, process's cbits): it is
-- loaded into the compiler when a splice first calls a C function the compiler lacks.
module Main where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import qualified Data.Text as T
import Language.Haskell.TH.Syntax (lift, runIO)
import System.Directory (removeFile)
import System.IO
import System.Posix.Process (getProcessID)
import System.Process (readProcess)

main :: IO ()
main = do
  -- The first C call made by a thread the splice forks.
  print $(runIO (do
    v <- newEmptyMVar
    _ <- forkIO (putMVar v $! T.length (T.pack "\233t\233"))
    takeMVar v) >>= lift)
  print $(lift (T.length (T.pack "h\233llo w\246rld"), T.unpack (T.take 3 (T.drop 2 (T.pack "abcdefg")))))
  print $(runIO (do
    pid <- getProcessID
    let path = "/tmp/hsc-th-splice-foreign-calls-" ++ show pid ++ ".txt"
    writeFile path "0123456789"
    res <- withFile path ReadMode (\h -> do
      hSeek h AbsoluteSeek 3
      hSeek h RelativeSeek 2
      c <- hGetChar h
      p <- hTell h
      pure (c, p))
    removeFile path
    pure res) >>= lift)
  putStr $(runIO (readProcess "echo" ["hi"] "") >>= lift)
