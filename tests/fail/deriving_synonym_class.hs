module Main where

type NotAClass a = Int

data D = D deriving NotAClass

main :: IO ()
main = pure ()
