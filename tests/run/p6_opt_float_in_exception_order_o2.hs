module Main where
import Control.Exception (ErrorCall(..), evaluate, try)

f :: Bool -> Int -> Int
f cond x =
  let a = error "err-A"
      b = error "err-B"
  in if cond then (if x > 0 then a else b) else x + 1

chk :: Int -> IO ()
chk v = do
  r <- try (evaluate v) :: IO (Either ErrorCall Int)
  case r of
    Left (ErrorCall m) -> putStrLn (take 5 m)
    Right n -> print n

main :: IO ()
main = do
  chk (f False 10)
  chk (f True 1)
  chk (f True 0)
