{-# LANGUAGE Safe #-}
{-# LANGUAGE TemplateHaskell #-}
module Main where

x :: Int
x = $(pure (error "unused"))

main :: IO ()
main = print x
