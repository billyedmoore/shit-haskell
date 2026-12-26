module Main where

import System.Exit (ExitCode(..))
import System.Process

main :: IO ()
main = do
  out1 <- readProcess "/bin/sh" ["-c", "cat"] "hello-stdin"
  (ec2, out2, err2) <- readProcessWithExitCode "/bin/sh" ["-c", "echo out; echo err >&2; exit 7"] ""
  print (out1, ec2, out2, err2)
