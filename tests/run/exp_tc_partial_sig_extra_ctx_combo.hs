{-# LANGUAGE NamedWildCards, PartialTypeSignatures #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}
module Main where

-- Explicit constraint combined with extra-constraints wildcard `_ =>`.
eqShow :: (Eq a, _) => a -> a -> String
eqShow x y = if x == y then "same:" ++ show x else show x ++ "/=" ++ show y

-- Local let binding with partial signature + expression type signature wildcard.
useLocal :: Int -> (Int, String)
useLocal n =
  let step :: _ => _ -> _
      step k = k * 3 + 1
      tag :: _ => _a -> String
      tag v = show v
  in ((step n :: _), tag (step n))

main :: IO ()
main = do
  putStrLn (eqShow (4 :: Int) 4)
  putStrLn (eqShow (4 :: Int) 5)
  print (useLocal 10)
