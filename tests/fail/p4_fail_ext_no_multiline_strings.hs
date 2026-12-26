{-# LANGUAGE NoMultilineStrings #-}
module Main where
s :: String
s = """
hello
"""
main :: IO ()
main = putStrLn s
