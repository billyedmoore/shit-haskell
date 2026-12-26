{-# LANGUAGE TypeFamilies, TypeFamilyDependencies, DataKinds #-}
module Main where

type family IsInt a :: Bool where
  IsInt Int = 'True
  IsInt _   = 'False

type family Inj a = r | r -> a
type instance Inj Int  = String
type instance Inj Bool = [Int]

fromInj :: Inj a ~ String => a -> String
fromInj _ = "deduced-int"

class Container c where
  type Elem c
  type Elem c = Int
  firstElem :: c -> Elem c

newtype IntBag = IntBag [Int]
instance Container IntBag where
  firstElem (IntBag (x:_)) = x
  firstElem (IntBag [])    = 0

newtype StrBag = StrBag [String]
instance Container StrBag where
  type Elem StrBag = String
  firstElem (StrBag (x:_)) = x
  firstElem (StrBag [])    = ""

isIntWitness :: IsInt Int ~ 'True => Int -> Int
isIntWitness = id

main :: IO ()
main = do
  print (isIntWitness 7)
  putStrLn (fromInj (0 :: Int))
  print (firstElem (IntBag [10, 20]))
  putStrLn (firstElem (StrBag ["ok"]))
