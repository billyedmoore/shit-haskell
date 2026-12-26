{-# LANGUAGE TemplateHaskell #-}
module P4FailQQ (expOnlyQQ) where

import Language.Haskell.TH.Quote

expOnlyQQ :: QuasiQuoter
expOnlyQQ = QuasiQuoter
  { quoteExp  = \s -> [| s |]
  , quotePat  = \_ -> fail "no pat"
  , quoteType = \_ -> fail "no type"
  , quoteDec  = \_ -> fail "no dec"
  }
