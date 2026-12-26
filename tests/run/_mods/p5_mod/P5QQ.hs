{-# LANGUAGE TemplateHaskell #-}
module P5QQ (mini) where

import Data.Char (isSpace)
import Language.Haskell.TH
import Language.Haskell.TH.Quote (QuasiQuoter(..))

trim :: String -> String
trim = f . f where f = reverse . dropWhile isSpace

mini :: QuasiQuoter
mini = QuasiQuoter
  { quoteExp  = \s -> do
      let n = read (trim s) :: Integer
      litE (integerL (n * 2))
  , quotePat  = \s -> do
      let n = read (trim s) :: Integer
      litP (integerL n)
  , quoteType = \s ->
      case trim s of
        "int"  -> conT ''Int
        "pair" -> appT (appT (tupleT 2) (conT ''Int)) (conT ''String)
        other  -> fail ("unknown mini type: " ++ other)
  , quoteDec  = \s -> do
      let [nm, val] = words s
          v = read val :: Integer
      pure [ValD (VarP (mkName nm)) (NormalB (LitE (IntegerL v))) []]
  }
