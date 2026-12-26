{-# LANGUAGE TemplateHaskellQuotes #-}
module QuoteHelper (mkWrap, mkPair, mkSec) where

import Language.Haskell.TH (Q, Exp)

-- Mirrors yesod-core's `redirectUrlFn <- [e| toTextUrl . WithParentArgs () |]`:
-- `WithParentArgs` and `(:+)` are not in scope here, so GHC emits `UnboundVarE`
-- and resolves them as data constructors at the splice site.
mkWrap :: Q Exp
mkWrap = [e| show . WithParentArgs () |]

mkPair :: Q Exp
mkPair = [e| (1 :: Int) :+ (2 :: Int) |]

mkSec :: Q Exp
mkSec = [e| ((10 :: Int) :+) |]
