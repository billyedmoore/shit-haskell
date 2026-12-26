{-# LANGUAGE TemplateHaskellQuotes #-}
module Main where

import Language.Haskell.TH

sampleFn :: Int -> Int
sampleFn n = n + 1

main :: IO ()
main = do
  e <- runQ [| sampleFn 10 |]
  p <- runQ [p| Just x |]
  t <- runQ [t| Maybe Int |]
  d <- runQ [d| foo x = x |]
  putStrLn (nameBase 'sampleFn ++ ":" ++ nameBase ''Maybe)
  print (case e of AppE _ _ -> True; _ -> False)
  print (case p of ConP {} -> True; _ -> False)
  print (case t of AppT _ _ -> True; _ -> False)
  print (length d)
