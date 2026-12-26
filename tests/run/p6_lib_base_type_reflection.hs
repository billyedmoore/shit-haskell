{-# LANGUAGE GADTs, TypeApplications #-}
module Main where
import Data.Type.Equality
import Data.Typeable (cast, gcast)
import Type.Reflection

main :: IO ()
main = do
  let rInt = typeRep @Int
      rStr = typeRep @String
      rFn  = typeRep @(Int -> Bool)
  print (show rInt, show (typeRepTyCon rInt))
  print (case eqTypeRep rInt (typeRep @Int) of Just HRefl -> True; Nothing -> False)
  print (case eqTypeRep rInt rStr of Just HRefl -> True; Nothing -> False)
  print (show (SomeTypeRep rFn))
  print (cast (42 :: Int) :: Maybe Int, cast (42 :: Int) :: Maybe String)
  print (fmap show (gcast (Just (7 :: Int)) :: Maybe (Maybe Int)))
  case rFn of
    Fun arg res -> print (show arg, show res)
    _           -> putStrLn "not fun"
