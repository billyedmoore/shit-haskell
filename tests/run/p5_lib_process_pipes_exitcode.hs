module Main (main) where

import System.Cmd (rawSystem)
import System.Exit (ExitCode(..))
import System.IO (hPutStr, hClose, hGetContents)
import System.Process

main :: IO ()
main = do
  -- readProcess
  out1 <- readProcess "/bin/sh" ["-c", "cat"] "hello-pipe\nline2\n"
  print out1

  -- readProcessWithExitCode (success & non-zero exit + stderr)
  rOk <- readProcessWithExitCode "/bin/sh" ["-c", "echo out; echo err >&2; exit 0"] ""
  rFail <- readProcessWithExitCode "/bin/sh" ["-c", "echo bad >&2; exit 7"] ""
  print rOk
  print rFail

  -- createProcess with CreatePipe stdin/stdout/stderr
  (Just hin, Just hout, Just herr, ph) <- createProcess
    (proc "/bin/sh" ["-c", "tr a-z A-Z; echo side >&2"])
      { std_in = CreatePipe
      , std_out = CreatePipe
      , std_err = CreatePipe
      }
  hPutStr hin "mixedCase123"
  hClose hin
  sOut <- hGetContents hout
  sErr <- hGetContents herr
  length sOut `seq` length sErr `seq` pure ()
  ec <- waitForProcess ph
  print (sOut, sErr, ec)

  -- System.Cmd.rawSystem
  rc0 <- rawSystem "/bin/sh" ["-c", "exit 0"]
  rc3 <- rawSystem "/bin/sh" ["-c", "exit 3"]
  print (rc0, rc3)
