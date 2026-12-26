{-# LANGUAGE GADTs, ScopedTypeVariables #-}
module Main where
import Data.Dynamic (Dynamic, dynApply, fromDynamic, toDyn)
import Data.Typeable (Typeable, cast, eqT, gcast, (:~:)(..))

sameType :: forall a b. (Typeable a, Typeable b) => a -> b -> Bool
sameType _ _ = case eqT :: Maybe (a :~: b) of
  Just Refl -> True
  Nothing   -> False

main :: IO ()
main = do
  print (sameType (1 :: Int) (2 :: Int), sameType (1 :: Int) True)
  print (cast (42 :: Int) :: Maybe Int, cast (42 :: Int) :: Maybe String)
  print (gcast (Just (7 :: Int)) :: Maybe (Maybe Int))
  let dFn :: Dynamic
      dFn = toDyn ((+ 10) :: Int -> Int)
      dArg = toDyn (32 :: Int)
      dBad = toDyn "nope"
  print (dynApply dFn dArg >>= (fromDynamic :: Dynamic -> Maybe Int))
  print (dynApply dFn dBad >>= (fromDynamic :: Dynamic -> Maybe Int))
