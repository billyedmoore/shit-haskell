{-# LANGUAGE DataKinds, FlexibleContexts, TypeApplications #-}
module Main where
import GHC.TypeError (Unsatisfiable, unsatisfiable)
import GHC.TypeLits (ErrorMessage(..))

needImpossible :: Unsatisfiable ('Text "no way") => Int
needImpossible = unsatisfiable @('Text "no way")

main :: IO ()
main = print needImpossible
