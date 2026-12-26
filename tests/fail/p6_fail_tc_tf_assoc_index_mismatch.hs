{-# LANGUAGE TypeFamilies #-}
module Main where
class C a where
  type Elem a
instance C [a] where
  type Elem Int = Bool
main :: IO ()
main = pure ()
