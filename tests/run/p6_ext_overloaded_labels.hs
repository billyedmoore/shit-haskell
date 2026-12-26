{-# LANGUAGE OverloadedLabels, DataKinds, MultiParamTypeClasses, FlexibleInstances, ScopedTypeVariables, TypeApplications #-}
module Main where
import Data.Proxy
import GHC.OverloadedLabels
import GHC.TypeLits

newtype Key = Key String deriving Show

instance KnownSymbol s => IsLabel s Key where
  fromLabel = Key (symbolVal (Proxy @s))

main :: IO ()
main = do
  print (#alpha :: Key)
  print (#"kebab-case-label" :: Key)
