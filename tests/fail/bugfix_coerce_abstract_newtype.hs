module Main where
import AbsNT (Secret)
import Data.Coerce (coerce)

leak :: Int -> Secret
leak = coerce

main :: IO ()
main = print (leak 1)
