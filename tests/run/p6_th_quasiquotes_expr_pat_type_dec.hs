{-# LANGUAGE TemplateHaskell, QuasiQuotes #-}
module Main where
import THHelper

[litQQ| qqTopVal |]

fn :: [litQQ| type |] -> String
fn [litQQ| abc |] = "len3"
fn _ = "other"

main :: IO ()
main = print ([litQQ| hello |], fn 3, fn 9, qqTopVal :: Int)
