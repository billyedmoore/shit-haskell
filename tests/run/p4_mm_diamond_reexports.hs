module Main where

import LeftMod hiding (baseVal)
import RightMod (inspectItem)

main :: IO ()
main = do
  let x = mkLeft 5
      y = I2 "hello"
  print (x == I1 15, inspectItem x, inspectItem y)
