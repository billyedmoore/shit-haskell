{-# LANGUAGE OverloadedRecordDot, DuplicateRecordFields, NoFieldSelectors, DataKinds, MultiParamTypeClasses, FlexibleInstances #-}
module Main where

import GHC.Records (HasField (..))

data Address = Address
  { label :: String
  , city  :: String
  }

data Customer = Customer
  { ident   :: Int
  , label   :: String
  , address :: Address
  }

data Order = Order
  { ident    :: Int
  , customer :: Customer
  , total    :: Int
  }

instance HasField "summary" Order String where
  getField o = o.customer.label ++ "@" ++ o.customer.address.city ++ ":" ++ show o.total

getIdent :: HasField "ident" r Int => r -> Int
getIdent r = r.ident

main :: IO ()
main = do
  let o1 = Order
        { ident = 101
        , customer = Customer
            { ident = 7
            , label = "Ada"
            , address = Address { label = "HQ", city = "London" }
            }
        , total = 250
        }
      o2 = Order
        { ident = 102
        , customer = Customer
            { ident = 8
            , label = "Grace"
            , address = Address { label = "Lab", city = "Boston" }
            }
        , total = 400
        }
      orders = [o1, o2]
  putStrLn o1.customer.address.city
  putStrLn o1.summary
  putStrLn o2.summary
  print (getIdent o1, getIdent o1.customer)
  print (map (.customer.label) orders)
  print (map (.customer.address.label) orders)
  let o1' = o1 { total = 999 }
  putStrLn o1'.summary
