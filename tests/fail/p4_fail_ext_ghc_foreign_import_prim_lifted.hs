{-# LANGUAGE GHCForeignImportPrim, MagicHash, UnliftedFFITypes #-}
module Main where
foreign import prim "my_prim" myPrim :: Int -> Int
main :: IO ()
main = pure ()
