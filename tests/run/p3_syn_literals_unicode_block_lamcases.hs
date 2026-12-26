{-# LANGUAGE BinaryLiterals, BlockArguments, HexFloatLiterals, LambdaCase, LexicalNegation, MultilineStrings, MultiWayIf, NumDecimals, NumericUnderscores, UnicodeSyntax #-}
module Main where

step ∷ Int → Int
step = \case
  0 → 100
  n → n * 2

pairOp ∷ Int → Bool → Int
pairOp = \cases
  0 True  → 1
  0 False → 2
  n True  → n + 10
  n False → -n

classify ∷ Int → String
classify n = if
  | n < 0     → "neg"
  | n == 0    → "zero"
  | otherwise → "pos"

applyInt ∷ (Int → Int) → Int → Int
applyInt f x = f x

main ∷ IO ()
main = do
  let bigInt  = 1.5e4 ∷ Int
      binVal  = 0b1010_0101 ∷ Int
      hexFlt  = 0x1.8p3 ∷ Double
      negArg  = applyInt negate -5
      ml      = """
                line1
                  line2
                """
  print (bigInt, binVal, hexFlt, negArg)
  print (step 0, step 7)
  print (pairOp 0 True, pairOp 0 False, pairOp 5 True, pairOp 5 False)
  putStrLn (classify (-3) ++ "," ++ classify 0 ++ "," ++ classify 9)
  putStrLn (show ml)
  print $ flip applyInt 41 \x → x + 1
