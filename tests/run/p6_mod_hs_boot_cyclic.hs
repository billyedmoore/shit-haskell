module Main where
import BootA
import BootB

main :: IO ()
main = do
  -- Touch to refresh oracle cache after BootA.hs-boot update
  let t = NodeA (NodeB (LeafA 10) (NodeA (LeafB 20)))
  print (sumA t, valOf t, sumB (LeafB 5))
