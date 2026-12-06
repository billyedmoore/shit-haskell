module Main where

class Box item where
  measure :: item -> Int

measureBox x = measure x

main :: IO ()
main = pure ()
