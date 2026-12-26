{-# LANGUAGE ExtendedDefaultRules #-}
module Main where
class Custom a where
  custom :: a
instance Custom Char where
  custom = 'a'
instance Custom Bool where
  custom = True
main :: IO ()
main = print (custom `seq` (1 :: Int))
