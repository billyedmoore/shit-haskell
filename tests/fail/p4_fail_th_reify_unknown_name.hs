{-# LANGUAGE TemplateHaskell #-}
module Main where

import Language.Haskell.TH

main :: IO ()
main = print ($(do
  m <- lookupValueName "definitelyDoesNotExist"
  case m of
    Nothing -> fail "missing symbol"
    Just n  -> varE n) :: Int)
