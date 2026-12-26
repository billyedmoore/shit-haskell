module Main where
import NodeA
import NodeB

main :: IO ()
main = do
  let t = LinkB 1 (LinkA 2 (LinkB 3 (LeafB 4)))
  print (sumA t)
