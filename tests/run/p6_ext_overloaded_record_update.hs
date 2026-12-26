{-# LANGUAGE OverloadedRecordDot, OverloadedRecordUpdate, RebindableSyntax, DataKinds, MultiParamTypeClasses, FunctionalDependencies, FlexibleInstances, AllowAmbiguousTypes, ScopedTypeVariables, TypeApplications #-}
module Main where
import Prelude
import GHC.Records (HasField(..))
import GHC.TypeLits (Symbol)

class SetField (x :: Symbol) r a | x r -> a where
  setField :: r -> a -> r

data Pt = Pt { px :: Int, py :: Int } deriving Show

instance SetField "px" Pt Int where
  setField (Pt _ y) v = Pt v y

instance SetField "py" Pt Int where
  setField (Pt x _) v = Pt x v

main :: IO ()
main = do
  let p0 = Pt 1 2
      p1 = p0 { px = 10, py = 20 }
  print (p0, p1)
