{-# LANGUAGE TypeInType #-}
module Main where
import Data.Kind (Type)

data ProxyK (k :: Type) (a :: k) = ProxyK deriving Show

main :: IO ()
main = print (ProxyK :: ProxyK Type Int)
