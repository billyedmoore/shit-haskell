{-# LANGUAGE NoTemplateHaskellQuotes #-}
module Main where
import Language.Haskell.TH
q :: Q Exp
q = [| 1 :: Int |]
main :: IO ()
main = pure ()
