{-# LANGUAGE TypeFamilyDependencies #-}
module Main where

type family Key a = r | r -> a
type instance Key Int = String
type instance Key Bool = [Int]

class Lookup a where
  mkKey :: a -> Key a

instance Lookup Int where
  mkKey n = "int:" ++ show n

instance Lookup Bool where
  mkKey b = if b then [1] else [0]

checkInt :: String
checkInt = mkKey (fromInteger 7)

main :: IO ()
main = do
  putStrLn checkInt
  print (mkKey True)
