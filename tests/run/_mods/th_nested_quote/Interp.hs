{-# LANGUAGE TemplateHaskell #-}
-- Like string-interpolate's `outputToExp`: the inner quotation refers to the lambda the outer
-- one binds (the same level), so it names it rather than lifting a value.
module Interp (wrapped, adder) where

import Language.Haskell.TH

wrapped :: [String] -> Q Exp
wrapped segs = [| (\proxy -> $(finish [| proxy |])) "<" |]
  where
    finish :: Q Exp -> Q Exp
    finish p = [| $p ++ $(go p segs) |]
    go p [] = [| ">" |]
    go p (s : rest) = [| s ++ $p ++ $(go p rest) |]

-- A value of the splice's own code is still lifted.
adder :: Int -> Q Exp
adder n = [| \x -> $(let y = n * 2 in [| x + y |]) |]
