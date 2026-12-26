module Main where

import Control.Exception (bracket)
import Data.List (sort)
import System.Directory
import System.Environment
import System.Exit (ExitCode(..))
import System.FilePath
import System.IO
import System.Process (readProcess, readProcessWithExitCode)

-- Covers System.FilePath, System.Directory, System.IO (openTempFile, UTF-8,
-- seek/tell), System.Environment (withArgs/withProgName/setEnv/lookupEnv),
-- and System.Process (readProcess / readProcessWithExitCode).

main :: IO ()
main = do
  -- 1. System.FilePath pure operations
  let p = "/usr/local" </> "bin" </> "tool.tar.gz"
  print (takeDirectory p, takeFileName p, splitExtension p, dropExtensions p)
  print (replaceExtension p ".zip", normalise "/a/./b//c/", makeRelative "/usr/local" p)

  -- 2. System.Environment
  envRes <- withProgName "demo-prog" $ withArgs ["--flag", "42"] $ do
    pn <- getProgName
    as <- getArgs
    pure (pn, as)
  print envRes
  setEnv "HSC_P3_TEST_VAR" "hello-env"
  v1 <- lookupEnv "HSC_P3_TEST_VAR"
  unsetEnv "HSC_P3_TEST_VAR"
  v2 <- lookupEnv "HSC_P3_TEST_VAR"
  print (v1, v2)

  -- 3. System.IO + System.Directory using atomic unique temp file -> dir
  tmp <- getTemporaryDirectory
  bracket
    (do (fp, h) <- openTempFile tmp "hsc-p3-dir"
        hClose h
        removeFile fp
        let d = fp ++ ".d"
        createDirectoryIfMissing True (d </> "sub")
        pure d)
    removePathForcibly
    $ \dir -> do
        let f1 = dir </> "sub" </> "data.txt"
            f2 = dir </> "sub" </> "renamed.txt"
        withFile f1 WriteMode $ \h -> do
          hSetEncoding h utf8
          hSetBuffering h (BlockBuffering Nothing)
          hPutStr h "hello-λ-world"
        withFile f1 ReadMode $ \h -> do
          hSetEncoding h utf8
          hSeek h AbsoluteSeek 6
          pos <- hTell h
          rest <- hGetContents h
          print (pos, length rest, rest)
        renameFile f1 f2
        e1 <- doesFileExist f1
        e2 <- doesFileExist f2
        ed <- doesDirectoryExist (dir </> "sub")
        entries <- sort <$> listDirectory (dir </> "sub")
        print (e1, e2, ed, entries)

  -- 4. System.Process deterministic commands
  out1 <- readProcess "/bin/echo" ["alpha", "beta"] ""
  (ec, out2, err2) <- readProcessWithExitCode "/bin/sh" ["-c", "printf 'out:%s' \"$1\"", "--", "99"] ""
  print (out1, ec == ExitSuccess, out2, err2)
