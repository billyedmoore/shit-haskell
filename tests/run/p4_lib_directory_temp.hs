module Main where

import Control.Exception (bracket)
import Data.List (sort)
import System.Directory
import System.FilePath ((</>))
import System.Posix.Process (getProcessID)

main :: IO ()
main = do
  tmp <- getTemporaryDirectory
  pid <- getProcessID
  let dir = tmp </> ("hsc_p4_dir_test_" ++ show pid)
  bracket
    (createDirectoryIfMissing True dir >> pure dir)
    removeDirectoryRecursive
    $ \d -> do
      let f1 = d </> "a.txt"
          f2 = d </> "b.txt"
      writeFile f1 "hello"
      e1 <- doesDirectoryExist d
      e2 <- doesFileExist f1
      renameFile f1 f2
      e3 <- doesFileExist f1
      e4 <- doesFileExist f2
      contents <- readFile f2
      entries <- sort <$> listDirectory d
      print (e1, e2, e3, e4, contents, entries)
