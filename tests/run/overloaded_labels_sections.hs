{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DataKinds #-}
module Main where

import GHC.OverloadedLabels (IsLabel(..))
import GHC.TypeLits (KnownSymbol, symbolVal)
import Data.Proxy (Proxy(..))

newtype Label = Label String deriving (Eq, Show)

instance KnownSymbol s => IsLabel s Label where
  fromLabel = Label (symbolVal (Proxy :: Proxy s))

showLabel :: Label -> String
showLabel (Label s) = "label:" ++ s

combine :: Label -> Label -> String
combine (Label a) (Label b) = a ++ "+" ++ b

main :: IO ()
main = do
  -- Without UnboxedTuples, `(#foo)` and `(#foo `combine`)` must parse as
  -- parenthesized overloaded labels / sections, not unboxed tuples.
  putStrLn (showLabel (#foo))
  putStrLn (showLabel ((#bar)))
  putStrLn ((#left `combine`) #right)
  putStrLn ((`combine` #rhs) #lhs)
  putStrLn ((showLabel . id) (#baz))
