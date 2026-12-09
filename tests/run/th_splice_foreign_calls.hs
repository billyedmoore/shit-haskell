{-# LANGUAGE TemplateHaskell #-}
-- Splices that call C functions the interpreter does not know (text's cbits, a CApi constant,
-- process's cbits) run as a native program instead.
module Main where

import qualified Data.Text as T
import Language.Haskell.TH.Syntax (lift, runIO)
import System.IO
import System.Process (readProcess)

main :: IO ()
main = do
  print $(lift (T.length (T.pack "h\233llo w\246rld"), T.unpack (T.take 3 (T.drop 2 (T.pack "abcdefg")))))
  print $(runIO (do
    let path = "/tmp/hsc-th-splice-foreign-calls.txt"
    writeFile path "0123456789"
    withFile path ReadMode (\h -> do
      hSeek h AbsoluteSeek 3
      hSeek h RelativeSeek 2
      c <- hGetChar h
      p <- hTell h
      pure (c, p))) >>= lift)
  putStr $(runIO (readProcess "echo" ["hi"] "") >>= lift)
