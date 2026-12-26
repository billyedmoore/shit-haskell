module Main (module A, module B, main) where
import A
import B
main :: IO ()
main = pure ()
