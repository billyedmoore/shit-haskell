{-# LANGUAGE TemplateHaskellQuotes #-}
module Main where
import Language.Haskell.TH.Syntax (Name, nameBase)

main :: IO ()
main = do
  let n1 :: Name
      n1 = 'Just
      n2 :: Name
      n2 = ''Maybe
  print (nameBase n1, nameBase n2)
