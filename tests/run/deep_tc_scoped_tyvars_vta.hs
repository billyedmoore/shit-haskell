{-# LANGUAGE AllowAmbiguousTypes, ScopedTypeVariables, TypeApplications #-}
module Main where

import Data.Proxy (Proxy (..))

class TypeLabel a where
  typeLabel :: String

instance TypeLabel Int where
  typeLabel = "Int"

instance TypeLabel Bool where
  typeLabel = "Bool"

instance TypeLabel Char where
  typeLabel = "Char"

instance TypeLabel a => TypeLabel [a] where
  typeLabel = "[" ++ typeLabel @a ++ "]"

instance (TypeLabel a, TypeLabel b) => TypeLabel (a, b) where
  typeLabel = "(" ++ typeLabel @a ++ "," ++ typeLabel @b ++ ")"

labelViaProxy :: forall a. TypeLabel a => Proxy a -> String
labelViaProxy _ = "Proxy<" ++ typeLabel @a ++ ">"

pairWithRead :: forall a b. (Read a, Read b, TypeLabel a, TypeLabel b) => String -> String -> (String, a, b)
pairWithRead sa sb =
  let x :: a
      x = read sa
      y :: b
      y = read sb
  in (typeLabel @(a, b), x, y)

main :: IO ()
main = do
  putStrLn (typeLabel @Int)
  putStrLn (typeLabel @Bool)
  putStrLn (typeLabel @[Int])
  putStrLn (typeLabel @(Int, [Char]))
  putStrLn (labelViaProxy (Proxy @Int))
  putStrLn (labelViaProxy (Proxy @(Bool, Int)))
  print (pairWithRead @Int @Bool "42" "True")
  print (pairWithRead @[Int] @Char "[1,2,3]" "'z'")
