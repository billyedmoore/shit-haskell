module Main where
import EvenMod
import OddMod

main :: IO ()
main = do
  let e0 = ENil :: EvenList Int
      o1 = OCons 10 e0
      e2 = ECons 20 o1
      o3 = OCons 30 e2
      e4 = ECons 40 o3
  print (isEvenLen e0, oddCheck o1, isEvenLen e2, oddCheck o3, isEvenLen e4)
  print (sumEven e0, sumOdd o1, sumEven e2, sumOdd o3, sumEven e4)
