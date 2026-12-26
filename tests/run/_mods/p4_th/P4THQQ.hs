{-# LANGUAGE TemplateHaskell #-}
module P4THQQ (p4qq, expOnlyQQ) where

import Language.Haskell.TH
import Language.Haskell.TH.Quote

trim :: String -> String
trim = f . f where f = reverse . dropWhile (`elem` " \t\r\n")

p4qq :: QuasiQuoter
p4qq = QuasiQuoter
  { quoteExp  = \s -> let n = read (trim s) :: Int in [| n * 2 |]
  , quotePat  = \s -> let n = read (trim s) :: Int in pure (LitP (IntegerL (fromIntegral n)))
  , quoteType = \s -> case trim s of
      "int"  -> [t| Int |]
      "bool" -> [t| Bool |]
      other  -> fail ("unknown qq type: " ++ other)
  , quoteDec  = \s -> do
      let nm = mkName (trim s)
      sig <- sigD nm [t| Int |]
      val <- valD (varP nm) (normalB [| 777 |]) []
      pure [sig, val]
  }

expOnlyQQ :: QuasiQuoter
expOnlyQQ = QuasiQuoter
  { quoteExp  = \s -> [| s |]
  , quotePat  = \_ -> fail "expOnlyQQ does not support patterns"
  , quoteType = \_ -> fail "expOnlyQQ does not support types"
  , quoteDec  = \_ -> fail "expOnlyQQ does not support declarations"
  }
