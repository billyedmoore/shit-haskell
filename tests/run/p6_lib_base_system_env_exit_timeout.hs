module Main where
import Control.Concurrent (threadDelay)
import Control.Exception (try)
import System.Environment
import System.Exit
import System.Timeout

main :: IO ()
main = do
  setEnv "P6_TEST_ENV_VAR" "hello_p6"
  print =<< lookupEnv "P6_TEST_ENV_VAR"
  unsetEnv "P6_TEST_ENV_VAR"
  print =<< lookupEnv "P6_TEST_ENV_VAR"
  args <- withArgs ["a", "b", "c"] getArgs
  print args
  r1 <- try (exitWith ExitSuccess) :: IO (Either ExitCode ())
  r2 <- try (exitWith (ExitFailure 7)) :: IO (Either ExitCode ())
  print (r1, r2)
  t1 <- timeout 200000 (pure (42 :: Int))
  t2 <- timeout 20000 (threadDelay 500000 >> pure (99 :: Int))
  print (t1, t2)
