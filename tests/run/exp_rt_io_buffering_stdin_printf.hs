module Main where
import Control.Exception (catch)
import System.Exit
import System.IO
import Text.Printf

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  l1 <- getLine
  l2 <- getLine
  putStrLn (printf "l1=%s l2=%s hex=%04x f=%.2f" l1 l2 (255 :: Int) (3.14159 :: Double))
  ec <- (exitWith (ExitFailure 7) >> pure ExitSuccess) `catch` (\(e :: ExitCode) -> pure e)
  print ec
