{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE GADTs #-}
module Main
  ( main
  , type (Data.Type.Equality.~)
  , type (Data.Type.Equality.~~)
  ) where

import qualified Data.Type.Equality

castEq :: (a Data.Type.Equality.~ b) => a -> b
castEq x = x

main :: IO ()
main = print (castEq (42 :: Int) :: Int)
