module Main where
import BootLowerA (stepA)

main :: IO ()
main = print (stepA 4)
