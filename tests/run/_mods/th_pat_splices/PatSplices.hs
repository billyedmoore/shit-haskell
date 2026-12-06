{-# LANGUAGE TemplateHaskell #-}
module PatSplices where

import Language.Haskell.TH
import Language.Haskell.TH.Quote

pairPat :: Q Pat
pairPat = [p| (a, b) |]

justXPat :: Q Pat
justXPat = conP 'Just [varP (mkName "x")]

litZeroPat :: Q Pat
litZeroPat = litP (integerL 0)

listTwoPat :: Q Pat
listTwoPat = listP [varP (mkName "h1"), varP (mkName "h2")]

wildPairPat :: Q Pat
wildPairPat = tupP [wildP, varP (mkName "v")]

asPatHelper :: Q Pat
asPatHelper = asP (mkName "whole") (tupP [varP (mkName "p"), varP (mkName "q")])

nestedQuotePat :: Q Pat
nestedQuotePat = [p| (Just $(varP (mkName "inner")), _) |]

nestedInExp :: Q Exp
nestedInExp = [| \ $(pairPat) -> a * b |]

-- Pattern quasi-quoter: parses comma-separated variable names into a tuple pattern.
tupQQ :: QuasiQuoter
tupQQ = QuasiQuoter
  { quoteExp  = \_ -> fail "tupQQ: exp not supported"
  , quotePat  = \s -> tupP (map (varP . mkName . trim) (splitComma s))
  , quoteType = \_ -> fail "tupQQ: type not supported"
  , quoteDec  = \_ -> fail "tupQQ: dec not supported"
  }
  where
    trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')
    splitComma [] = []
    splitComma xs =
      let (a, b) = break (== ',') xs
      in case b of
           [] -> [a]
           (_ : r) -> a : splitComma r
