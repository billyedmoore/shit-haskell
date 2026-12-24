{-# LANGUAGE LinearTypes, DataKinds, TypeFamilies, TypeOperators, ScopedTypeVariables #-}
module Main where

import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(..))

type family IsMany f where
  IsMany (a -> b) = 'True
  IsMany (a %m -> b) = 'False

unsound :: forall m. Proxy m -> IsMany (Int %m -> Int) :~: 'False
unsound _ = Refl

main :: IO ()
main = putStrLn "unreachable"
