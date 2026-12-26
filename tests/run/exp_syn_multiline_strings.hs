{-# LANGUAGE MultilineStrings #-}
module Main where

s1 :: String
s1 = """
     hello
       world
     !
     """

s2 :: String
s2 = """
     line1

     line3
     """

s3 :: String
s3 = """
     alpha \
     \beta
     gamma\t1
     """

main :: IO ()
main = do
  print s1
  print s2
  print s3
