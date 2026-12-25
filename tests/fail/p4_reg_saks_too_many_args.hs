{-# LANGUAGE StandaloneKindSignatures #-}
module Main where

import Data.Kind (Type)

type BadK2 :: Type
data BadK2 a = BadK2 a

main :: IO ()
main = pure ()
