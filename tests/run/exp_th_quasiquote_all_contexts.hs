{-# LANGUAGE QuasiQuotes, TemplateHaskell #-}
module Main where
import ExpQQ (kv)

[kv|declared-by-qq|]

mkVal :: [kv|ignored|]
mkVal = [kv|hello|]

isHello :: [kv|ignored|] -> Bool
isHello [kv|hello|] = True
isHello _           = False

main :: IO ()
main = do
  putStrLn qqDeclared
  print mkVal
  print (isHello mkVal, isHello (3, "bye"))
