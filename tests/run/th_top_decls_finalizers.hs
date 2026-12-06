{-# LANGUAGE TemplateHaskell #-}
-- addTopDecls (from expression and declaration splices) and addModFinalizer / qAddModFinalizer
-- (LIFO order, nested finalizers, putQ/getQ sharing).
module Main where

import TopFin

$(declWithAddTop)

main :: IO ()
main = do
  print baseVal
  print $(addHelperAndCall 14)
  print $(addTwoDeclsAndCall 10)
  putStrLn $(registerFin "A" True)
  putStrLn $(registerFin "B" False)
