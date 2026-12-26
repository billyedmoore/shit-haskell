{-# LANGUAGE TemplateHaskell #-}
module QQAll4 where

import Language.Haskell.TH
import Language.Haskell.TH.Quote (QuasiQuoter(..))

trim :: String -> String
trim = f . f where f = reverse . dropWhile (`elem` " \t\n\r")

qq4 :: QuasiQuoter
qq4 = QuasiQuoter
  { quoteExp  = \s -> pure (LitE (IntegerL (read (trim s))))
  , quotePat  = \s -> pure (LitP (IntegerL (read (trim s))))
  , quoteType = \s -> case trim s of
      "int" -> pure (ConT ''Int)
      "str" -> pure (ConT ''String)
      _     -> fail "unknown type"
  , quoteDec  = \s -> do
      let [nm, val] = words (trim s)
      let n = mkName nm
      pure [ FunD n [Clause [] (NormalB (LitE (IntegerL (read val)))) []] ]
  }
