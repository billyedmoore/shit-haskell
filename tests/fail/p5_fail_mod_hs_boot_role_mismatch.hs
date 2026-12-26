module Main (main) where

import P5BadRoleA (wrapR)
import P5BadRoleB (R(..))

main :: IO ()
main = print (wrapR (1 :: Int))
