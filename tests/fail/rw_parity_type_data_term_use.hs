{-# LANGUAGE TypeData #-}
module Main where

type data Stage = Draft | Published

bad :: Stage
bad = Draft

main :: IO ()
main = seq bad (putStrLn "should not compile")
