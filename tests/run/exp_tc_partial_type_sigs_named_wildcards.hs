{-# LANGUAGE NamedWildCards, PartialTypeSignatures #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}
module Main where

addShow :: _ => _a -> _a -> String
addShow x y = show (x + y)

dupPair :: _a -> (_a, _)
dupPair x = (x, [x])

main :: IO ()
main = do
  putStrLn (addShow (3 :: Int) 4)
  putStrLn (addShow (1.5 :: Double) 2.25)
  print (dupPair 'k')
