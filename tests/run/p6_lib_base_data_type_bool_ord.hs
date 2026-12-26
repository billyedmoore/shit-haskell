{-# LANGUAGE DataKinds, TypeOperators, TypeApplications, ScopedTypeVariables #-}
module Main where
import Data.Proxy
import Data.Type.Bool
import Data.Type.Ord
import GHC.TypeNats

showBool :: forall b. (If b Int String ~ Int) => Proxy b -> String
showBool _ = "true-branch"

main :: IO ()
main = do
  print (showBool (Proxy @('True && 'True)))
  print (showBool (Proxy @('False || Not 'False)))
  print (natVal (Proxy @(Min 12 7)))
  print (natVal (Proxy @(Max 12 7)))
  print (natVal (Proxy @(OrdCond (Compare 3 5) 10 20 30)))
  print (natVal (Proxy @(OrdCond (Compare 5 5) 10 20 30)))
  print (natVal (Proxy @(OrdCond (Compare 7 5) 10 20 30)))
