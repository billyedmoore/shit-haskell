{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH

bad :: Int -> Int
bad x = $(litE (integerL (fromIntegral x)))

main :: IO ()
main = print (bad 1)
