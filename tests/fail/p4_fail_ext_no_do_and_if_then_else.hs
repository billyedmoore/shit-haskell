{-# LANGUAGE Haskell98, NoDoAndIfThenElse #-}
module Main where
f :: Bool -> IO Int
f b = do
  if b
  then return 1
  else return 2
main :: IO ()
main = f True >>= print
