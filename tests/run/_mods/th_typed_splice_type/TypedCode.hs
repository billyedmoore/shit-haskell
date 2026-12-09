{-# LANGUAGE TemplateHaskell #-}
module TypedCode (timesThree, bigInt, divider, twiceC) where

import Language.Haskell.TH
import Language.Haskell.TH.Syntax

-- The syntax is polymorphic (an untyped literal); only the Code type says it is an Int.
timesThree :: Code Q (Int -> Int)
timesThree = unsafeCodeCoerce [| \x -> x * 3 |]

bigInt :: Code Q Int
bigInt = unsafeCodeCoerce (litE (integerL (2 ^ (62 :: Int))))

-- Like quote-quot's quoteQuot: code for one width, picked by the caller's type.
divider :: Integer -> Code Q (Word -> Word)
divider d = unsafeCodeCoerce [| \x -> x `quot` $(litE (integerL d)) |]

twiceC :: Code Q (Int -> Int) -> Code Q (Int -> Int)
twiceC f = [|| \x -> $$f ($$f x) ||]
