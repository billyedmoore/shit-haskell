{-# LANGUAGE GHCForeignImportPrim, MagicHash, UnliftedFFITypes #-}
module Main where
import GHC.Exts

main :: IO ()
main = print (I# (10# +# 32#))
