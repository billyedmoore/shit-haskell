{-# LANGUAGE StandaloneKindSignatures #-}
module Main where

import Data.Kind (Type)

type BadK :: Type -> Type
data BadK = BadK

main :: IO ()
main = pure ()
