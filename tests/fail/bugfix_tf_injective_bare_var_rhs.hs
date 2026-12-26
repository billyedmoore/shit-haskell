{-# LANGUAGE TypeFamilyDependencies #-}
module Main where
type family InjG a = r | r -> a
type instance InjG (Maybe a) = a
main :: IO ()
main = pure ()
