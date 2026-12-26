module Main where
type LoopA = LoopB
type LoopB = LoopA
x :: LoopA
x = undefined
main :: IO ()
main = pure ()
