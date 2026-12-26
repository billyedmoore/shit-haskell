{-# LANGUAGE TypeFamilies, DataKinds #-}
module Main where
type family Flip (b :: Bool) :: Bool where
  Flip 'True  = 'False
  Flip 'False = 'True
data Proxy (a :: Bool) = Proxy
bad :: Proxy (Flip 'True) -> Proxy 'True
bad x = x
main :: IO ()
main = pure ()
