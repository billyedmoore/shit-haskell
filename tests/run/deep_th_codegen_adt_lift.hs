{-# LANGUAGE TemplateHaskell #-}
module Main where

import Language.Haskell.TH.Syntax (lift)
import MkDecls

mkModeDecls

classifyPair :: (Int, Int) -> String
classifyPair $(zeroSndPat) = "second-is-zero"
classifyPair (a, b)        = "pair:" ++ show (a + b)

main :: IO ()
main = do
  let modes = [Fast, Safe, Custom 17]
  print modes
  print (map modeScore modes)
  print (Fast == Fast, Fast == Safe)
  let palette = $(lift [Red, Green, Blue])
  print palette
  print ($$(typedFormula) 5 4, $$(typedFormula) 10 (-2))
  print (map classifyPair [(7, 0), (3, 4), (0, 0), (1, -1)])
