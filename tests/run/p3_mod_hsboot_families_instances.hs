module Main where
import BootA
import BootB

main :: IO ()
main = do
  let tree = ANode (BWrap (ANode (BWrap (ALeaf 5) (N 3))) (N 2))
  print (runCycle tree)
