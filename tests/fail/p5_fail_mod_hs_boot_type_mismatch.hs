module Main (main) where

import P5BadBootA (useVal)
import P5BadBootB (val)

main :: IO ()
main = print (useVal 5, val 5)
