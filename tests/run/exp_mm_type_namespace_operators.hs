{-# LANGUAGE ExplicitNamespaces, TypeOperators #-}
module Main where
import NsOps (type (<+>), (<+>))

mk :: Int -> Int <+> String
mk n = Left (n <+> 5)

main :: IO ()
main = print (mk 3)
