{-# LANGUAGE LambdaCase #-}
module Main where

data Color = Red | Green | Blue
data Six = S1 | S2 | S3 | S4 | S5 | S6

colorCode :: Color -> Int
colorCode Red = 1
colorCode Green = 2

caseColor :: Color -> Int
caseColor c = case c of
  Red -> 10
  Blue -> 30

lamColor :: Color -> Int
lamColor = \case
  Green -> 20
  Blue -> 30

nestedMaybe :: Maybe (Maybe Bool) -> Int
nestedMaybe Nothing = 0
nestedMaybe (Just Nothing) = 1
nestedMaybe (Just (Just True)) = 2

listAndTuple :: ([Int], Bool) -> Int
listAndTuple ([], True) = 0
listAndTuple ([_], True) = 1
listAndTuple (_, False) = 2

manyMissing :: Six -> Int
manyMissing S1 = 1

main :: IO ()
main = do
  print (colorCode Red, caseColor Blue, lamColor Green)
  print (nestedMaybe (Just (Just True)), listAndTuple ([1], True), manyMissing S1)
