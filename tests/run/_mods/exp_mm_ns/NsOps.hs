{-# LANGUAGE ExplicitNamespaces, TypeOperators #-}
module NsOps (type (<+>), (<+>)) where

type a <+> b = Either a b

(<+>) :: Int -> Int -> Int
a <+> b = a * 10 + b
