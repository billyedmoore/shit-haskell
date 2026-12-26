module Main where
import HideMod (SecretBox, mkBox)
unbox :: SecretBox -> Int
unbox (SecretBox n) = n
main :: IO ()
main = print (unbox (mkBox 1))
