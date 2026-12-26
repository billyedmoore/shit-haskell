{-# LANGUAGE ScopedTypeVariables, TypeApplications, GADTs #-}
module Main where

import Data.Dynamic
import Data.Typeable (Typeable, cast, eqT, typeOf)
import Data.Type.Equality ((:~:)(..), gcastWith)
import qualified Type.Reflection as TR

describeDyn :: Dynamic -> String
describeDyn d
  | Just (n :: Int) <- fromDynamic d = "Int:" ++ show (n + 1)
  | Just (s :: String) <- fromDynamic d = "Str:" ++ s
  | Just (b :: Bool) <- fromDynamic d = "Bool:" ++ show (not b)
  | otherwise = "Other:" ++ show (dynTypeRep d)

sameTypeAdd :: forall a b. (Typeable a, Typeable b, Num a) => a -> b -> Maybe a
sameTypeAdd x y = case eqT @a @b of
  Just p -> Just (gcastWith p (x + y))
  Nothing -> Nothing

inspectRep :: TR.TypeRep a -> String
inspectRep (TR.Fun a b) = "(" ++ inspectRep a ++ " -> " ++ inspectRep b ++ ")"
inspectRep (TR.App f x) = "(" ++ inspectRep f ++ " " ++ inspectRep x ++ ")"
inspectRep (TR.Con c)   = TR.tyConName c

main :: IO ()
main = do
  let ds = [toDyn (10 :: Int), toDyn "abc", toDyn True, toDyn (3.5 :: Double)]
  print (map describeDyn ds)
  let fn = toDyn ((+ 100) :: Int -> Int)
      arg = toDyn (23 :: Int)
      badArg = toDyn "nope"
  print (fmap describeDyn (dynApply fn arg), fmap describeDyn (dynApply fn badArg))
  print (sameTypeAdd (5 :: Int) (7 :: Int), sameTypeAdd (5 :: Int) True)
  print (inspectRep (TR.typeRep @(Int -> Maybe Bool)))
  case TR.eqTypeRep (TR.typeRep @(Maybe Int)) (TR.typeRep @(Maybe Int)) of
    Just TR.HRefl -> putStrLn "HRefl-ok"
    Nothing -> putStrLn "HRefl-fail"
  print (cast (Just (4 :: Int)) :: Maybe (Maybe Int), cast (Just 'a') :: Maybe (Maybe Int))
  print (typeOf (1 :: Int) == typeOf (2 :: Int), typeOf (1 :: Int) == typeOf True)
