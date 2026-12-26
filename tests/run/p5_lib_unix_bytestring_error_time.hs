{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Exception (IOException, bracket, try)
import qualified Data.ByteString.Char8 as BS
import System.Directory (getTemporaryDirectory, removePathForcibly, createDirectoryIfMissing)
import qualified System.Posix.Env.ByteString as PEnv
import System.Posix.Error (throwErrnoPathIfMinus1)
import qualified System.Posix.Files.ByteString as PF
import System.Posix.IO
import System.Posix.Process (getProcessID)
import System.Posix.Time (epochTime)

main :: IO ()
main = do
  pid <- getProcessID
  print (pid > 0)
  et <- epochTime
  print (et > 1500000000)

  -- Posix.Env.ByteString
  let k = "HSC_P5_UNIX_BS_ENV"
  PEnv.unsetEnv k
  e0 <- PEnv.getEnv k
  PEnv.setEnv k "posix-val" True
  e1 <- PEnv.getEnv k
  PEnv.unsetEnv k
  e2 <- PEnv.getEnv k
  print (e0, e1, e2)

  -- Posix.IO + Posix.Files.ByteString (regular file & symlink)
  tmpBase <- getTemporaryDirectory
  let workDir = tmpBase ++ "/hsc_p5_unix_test_" ++ show pid
  bracket (createDirectoryIfMissing True workDir >> pure workDir) removePathForcibly $ \dir -> do
    let fPath = dir ++ "/data.txt"
        fBS   = BS.pack fPath
        lBS   = BS.pack (dir ++ "/link.txt")
    fd <- createFile fPath PF.stdFileMode
    nWritten <- fdWrite fd "unix-io-payload"
    closeFd fd
    fd2 <- openFd fPath ReadOnly defaultFileFlags
    (got, nRead) <- fdRead fd2 64
    closeFd fd2
    st <- PF.getFileStatus fBS
    PF.createSymbolicLink fBS lBS
    lst <- PF.getSymbolicLinkStatus lBS
    target <- PF.readSymbolicLink lBS
    print (nWritten, got, nRead, PF.isRegularFile st, PF.fileSize st, PF.isSymbolicLink lst, target == fBS)

    -- Posix.Error
    errRes <- try @IOException $
      throwErrnoPathIfMinus1 "testOp" (dir ++ "/missing") (pure (-1 :: Int))
    print (either (const "errno-threw") (const "unexpected") errRes)
