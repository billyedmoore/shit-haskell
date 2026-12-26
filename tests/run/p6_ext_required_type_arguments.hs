{-# LANGUAGE RequiredTypeArguments, ExplicitNamespaces, ScopedTypeVariables, TypeApplications #-}
module Main where
import Data.Typeable

showTypeOf :: forall a -> Typeable a => String
showTypeOf (type t) = show (typeRep (Proxy @t))

parseAs :: forall a -> Read a => String -> a
parseAs (type t) s = read @t s

main :: IO ()
main = do
  putStrLn (showTypeOf Int)
  putStrLn (showTypeOf (Maybe Bool))
  print (parseAs Int "42" + 8)
  print (parseAs (type [Bool]) "[True,False]")
