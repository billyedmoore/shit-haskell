{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies, FlexibleInstances, UndecidableInstances #-}
module Main where

class Convert a b | a -> b where
  conv :: a -> b

instance Convert Int String where
  conv n = "int:" ++ show n

instance Convert Bool Int where
  conv True  = 1
  conv False = 0

instance Convert a b => Convert [a] [b] where
  conv = map conv

convAndShow :: (Convert a b, Show b) => a -> String
convAndShow x = show (conv x)

main :: IO ()
main = do
  putStrLn (convAndShow (42 :: Int))
  putStrLn (convAndShow True)
  putStrLn (convAndShow False)
  putStrLn (convAndShow [1, 2, 3 :: Int])
  putStrLn (convAndShow [True, False, True])
