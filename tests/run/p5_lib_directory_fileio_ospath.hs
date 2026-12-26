{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Exception (bracket)
import qualified Data.ByteString.Lazy.Char8 as BSL
import Data.List (sort)
import qualified System.Directory as D
import qualified System.Directory.OsPath as DO
import qualified System.File.OsPath as FO
import qualified System.OsPath as OP
import System.Posix.Process (getProcessID)

main :: IO ()
main = do
  pid <- getProcessID
  tmpBase <- D.getTemporaryDirectory
  let workDir = tmpBase ++ "/hsc_p5_dir_test_" ++ show pid
  bracket (D.createDirectoryIfMissing True workDir >> pure workDir) D.removePathForcibly $ \dir -> do
    dirOs <- OP.encodeUtf dir
    subName <- OP.encodeUtf "sub"
    let subOs = dirOs OP.</> subName
    DO.createDirectoryIfMissing True subOs
    file1Name <- OP.encodeUtf "hello.txt"
    file2Name <- OP.encodeUtf "renamed.txt"
    file3Name <- OP.encodeUtf "copied.txt"
    let f1 = subOs OP.</> file1Name
        f2 = subOs OP.</> file2Name
        f3 = subOs OP.</> file3Name

    FO.writeFile f1 "line1\nline2\n"
    e1 <- DO.doesFileExist f1
    d1 <- DO.doesDirectoryExist subOs
    sz <- DO.getFileSize f1
    contents <- FO.readFile f1
    DO.renameFile f1 f2
    DO.copyFile f2 f3
    e1After <- DO.doesFileExist f1
    entries <- DO.listDirectory subOs
    entryNames <- mapM OP.decodeUtf entries
    print (e1, d1, sz, BSL.unpack contents, e1After, sort entryNames)
