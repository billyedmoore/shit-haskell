{-# LANGUAGE DeriveGeneric #-}
module Main where
import Data.Binary
import GHC.Generics (Generic)

data Msg = Ping Int | Data String [Int] | Ack deriving (Show, Eq, Generic)
instance Binary Msg

main :: IO ()
main = do
  let msgs = [Ping 42, Data "hello" [1, 2, 3], Ack]
      enc = encode msgs
      dec = decode enc :: [Msg]
  print (dec == msgs, dec)
