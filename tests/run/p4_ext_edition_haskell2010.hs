{-# LANGUAGE Haskell2010 #-}
module Main where

data Empty

-- Haskell2010 enables DoAndIfThenElse and PatternGuards
check :: Maybe Int -> IO String
check mx = do
  if case mx of
       Just n | n > 0 -> True
       _ -> False
  then return "pos"
  else return "nonpos"

main :: IO ()
main = do
  a <- check (Just 3)
  b <- check (Just (-1))
  c <- check Nothing
  print (a, b, c)
