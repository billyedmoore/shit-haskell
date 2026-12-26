{-# LANGUAGE AllowAmbiguousTypes, TypeApplications, ScopedTypeVariables, TypeAbstractions #-}
module Main where

class TypeName a where
  typeName :: String

instance TypeName Int where typeName = "Int"
instance TypeName Bool where typeName = "Bool"
instance TypeName a => TypeName [a] where typeName = "[" ++ typeName @a ++ "]"

describePair :: forall a b. (TypeName a, TypeName b) => String
describePair = typeName @a ++ "," ++ typeName @b

withTypeAbs :: forall a. TypeName a => String
withTypeAbs @t = "abs:" ++ typeName @t

main :: IO ()
main = do
  putStrLn (typeName @[Int])
  putStrLn (describePair @Int @Bool)
  putStrLn (withTypeAbs @[Bool])
