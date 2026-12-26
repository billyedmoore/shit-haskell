{-# LANGUAGE Strict #-}
module Main where
import Control.Exception (SomeException, evaluate, try)

strictArg :: Int -> Int
strictArg _ = 42

lazyArg :: Int -> Int
lazyArg ~_ = 99

main :: IO ()
main = do
  r1 <- try (evaluate (strictArg (error "forced"))) :: IO (Either SomeException Int)
  r2 <- try (evaluate (lazyArg (error "not-forced"))) :: IO (Either SomeException Int)
  print (either (const "EXN") show r1, either (const "EXN") show r2)
