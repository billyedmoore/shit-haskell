-- Negative numeric literal patterns must match `negate (fromInteger k)` / `negate (fromRational k)`
-- per Haskell 2010 §3.17.2, not `fromInteger (-k)`.
module Main where

data Expr
  = Lit Integer
  | Frac Rational
  | Neg Expr
  deriving (Eq, Show)

instance Num Expr where
  fromInteger = Lit
  negate = Neg
  (+) = error "unused"
  (*) = error "unused"
  abs = error "unused"
  signum = error "unused"

instance Fractional Expr where
  fromRational = Frac
  recip = error "unused"

matchInt :: Expr -> String
matchInt (-1) = "matched -1"
matchInt _ = "other"

matchFrac :: Expr -> String
matchFrac (-2.5) = "matched -2.5"
matchFrac _ = "other"

main :: IO ()
main = do
  putStrLn (matchInt (Neg (Lit 1)))
  putStrLn (matchInt (Lit (-1)))
  putStrLn (matchFrac (Neg (Frac (5 / 2))))
  putStrLn (matchFrac (Frac (-5 / 2)))
