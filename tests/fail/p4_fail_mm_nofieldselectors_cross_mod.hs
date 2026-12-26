module Main where

import NoFSMod

main :: IO ()
main = print (secretField (SecretRec 5))
