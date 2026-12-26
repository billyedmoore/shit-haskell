module Main where
import System.Exit (ExitCode(..))
import System.Process

main :: IO ()
main = do
  (ec1, out1, err1) <- readProcessWithExitCode "/bin/sh" ["-c", "cat; echo err >&2"] "hello-stdin\n"
  (ec2, out2, _) <- readProcessWithExitCode "/bin/sh" ["-c", "exit 7"] ""
  print (ec1 == ExitSuccess, out1, err1)
  print (ec2 == ExitFailure 7, out2)
