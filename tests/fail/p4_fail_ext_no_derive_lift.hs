{-# LANGUAGE NoDeriveLift #-}
module Main where
import Language.Haskell.TH.Syntax (Lift)
data T = T deriving Lift
main :: IO ()
main = pure ()
