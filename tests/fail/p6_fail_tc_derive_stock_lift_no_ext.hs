{-# LANGUAGE Haskell2010, NoDeriveLift #-}
module Main where
import Language.Haskell.TH.Syntax (Lift)
data T = T Int deriving Lift
main :: IO ()
main = pure ()
