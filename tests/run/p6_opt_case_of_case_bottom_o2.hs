module Main where
import Control.Exception (ErrorCall(..), evaluate, try)

choose :: Int -> Either Int Int
choose 0 = error "zero-err"
choose 1 = Left (error "left-err")
choose 2 = Right 42
choose n = Left n

use :: Int -> Int
use k = case choose k of
  Left _  -> 10
  Right x -> x + 1

showRes :: Int -> IO ()
showRes k = do
  r <- try (evaluate (use k)) :: IO (Either ErrorCall Int)
  case r of
    Left (ErrorCall m) -> putStrLn ("ERR:" ++ take 8 m)
    Right v -> print v

main :: IO ()
main = mapM_ showRes [0, 1, 2, 3]
