{-# LANGUAGE QuasiQuotes #-}
module Main where

import P4FailQQ

bad :: [expOnlyQQ| int |]
bad = 1

main :: IO ()
main = print bad
