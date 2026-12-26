{-# LANGUAGE ImpredicativeTypes, RankNTypes #-}
module Main where

applyAll :: [forall a. a -> a] -> (Int, String)
applyAll [] = (42, "ok")
applyAll (f:fs) =
  let (i, s) = applyAll fs
  in (f i, f s)

applyMaybe :: Maybe (forall a. a -> a) -> (Int, Bool)
applyMaybe Nothing  = (0, False)
applyMaybe (Just f) = (f 7, f True)

main :: IO ()
main = do
  print (applyAll [id, id, \x -> x])
  print (applyMaybe (Just id))
  print (applyMaybe Nothing)
