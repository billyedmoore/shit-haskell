{-# LANGUAGE TypeFamilyDependencies #-}
module Main where
type family InjF a = r | r -> a
type instance InjF Int = Bool
type instance InjF Char = Bool
main :: IO ()
main = pure ()
