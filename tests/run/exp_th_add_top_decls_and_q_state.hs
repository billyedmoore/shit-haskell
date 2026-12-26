{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (addTopDecls, getQ, putQ)
import ThStateTypes (MyCounter(..))

$(do
  putQ (MyCounter 41)
  n <- newName "genHelper"
  addTopDecls
    [ SigD n (AppT (AppT ArrowT (ConT ''Int)) (ConT ''Int))
    , FunD n [Clause [VarP (mkName "x")] (NormalB (InfixE (Just (VarE (mkName "x"))) (VarE '(+)) (Just (LitE (IntegerL 1))))) []]
    ]
  pure [FunD (mkName "useGen") [Clause [] (NormalB (AppE (VarE n) (LitE (IntegerL 99)))) []]]
  )

savedVal :: Int
savedVal = $(do
  mc <- getQ :: Q (Maybe MyCounter)
  case mc of
    Just (MyCounter k) -> litE (integerL (fromIntegral (k + 1)))
    Nothing            -> litE (integerL (-1))
  )

main :: IO ()
main = print (useGen, savedVal)
