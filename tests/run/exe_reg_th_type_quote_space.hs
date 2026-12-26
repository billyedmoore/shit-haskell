{-# LANGUAGE TemplateHaskell #-}
-- Regression test for diagrams-postscript `Graphics.Rendering.Postscript`:
-- Template Haskell type-name quotes (`'' PostscriptFont`) may have whitespace
-- between `''` and the type constructor name.
module Main where

import Language.Haskell.TH (Name, nameBase)

data PostscriptFont = PF

fontName :: Name
fontName = '' PostscriptFont

main :: IO ()
main = putStrLn (nameBase fontName)
