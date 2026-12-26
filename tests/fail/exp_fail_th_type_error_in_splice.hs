{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH

bad :: Int
bad = $( [| "not-an-int" |] )

main :: IO ()
main = print bad
