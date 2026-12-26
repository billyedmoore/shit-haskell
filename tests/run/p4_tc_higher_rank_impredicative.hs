{-# LANGUAGE RankNTypes, ImpredicativeTypes, TypeApplications #-}
module Main where

applyPoly :: (forall a. a -> a) -> (Int, String)
applyPoly f = (f 42, f "hi")

rank3 :: ((forall a. a -> a) -> Int) -> Int
rank3 g = g id + 1

pickFirst :: [forall a. a -> a] -> (Int, Bool)
pickFirst (f:_) = (f 7, f True)
pickFirst []    = (0, False)

main :: IO ()
main = do
  print (applyPoly id)
  print (rank3 (\f -> f (10 :: Int)))
  let fs :: [forall a. a -> a]
      fs = [id, \x -> x]
  print (pickFirst fs)
  let m :: Maybe (forall a. a -> a)
      m = Just id
  case m of
    Just f  -> print (f @Int 99, f @Char 'z')
    Nothing -> putStrLn "none"
