{-# LANGUAGE RecordWildCards, NamedFieldPuns, OverloadedRecordDot, DuplicateRecordFields, DisambiguateRecordFields, DataKinds #-}
module Main where

import GHC.Records (HasField(..))

data Addr = Addr { city :: String, zipCode :: Int } deriving Show
data Person = Person { name :: String, age :: Int, addr :: Addr } deriving Show
data Company = Company { name :: String, addr :: Addr, staff :: Int } deriving Show

instance HasField "label" Person String where
  getField p = p.name ++ "@" ++ p.addr.city

describePerson :: Person -> String
describePerson Person{..} =
  let Addr{city, zipCode} = addr
  in name ++ "(" ++ show age ++ "):" ++ city ++ "-" ++ show zipCode

mkPerson :: String -> Int -> String -> Int -> Person
mkPerson name age city zipCode =
  let addr = Addr{..}
  in Person{..}

bumpAge :: Person -> Person
bumpAge p@Person{age} = p { age = age + 1 }

main :: IO ()
main = do
  let p = mkPerson "Alice" 30 "London" 1001
      c = Company { name = "Acme", addr = Addr "Paris" 75001, staff = 50 }
  putStrLn (describePerson p)
  putStrLn (describePerson (bumpAge p))
  print (p.name, p.addr.city, p.addr.zipCode, p.label)
  print (c.name, c.addr.city, c.staff)
  print (map (.addr.city) [p, mkPerson "Bob" 25 "Berlin" 10115])
  print (map (.name) [c, c { name = "Beta", staff = 99 }])
