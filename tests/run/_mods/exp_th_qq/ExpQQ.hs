{-# LANGUAGE TemplateHaskell #-}
module ExpQQ (kv) where
import Language.Haskell.TH
import Language.Haskell.TH.Quote

kv :: QuasiQuoter
kv = QuasiQuoter
  { quoteExp  = \s -> [| (length s, s) |]
  , quotePat  = \s -> [p| (_, $(litP (stringL s))) |]
  , quoteType = \_ -> [t| (Int, String) |]
  , quoteDec  = \s -> [d| qqDeclared :: String; qqDeclared = s |]
  }
