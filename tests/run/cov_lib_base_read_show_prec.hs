module Main where

import Text.Read

data Arith
  = Num Int
  | Add Arith Arith
  | Mul Arith Arith
  deriving Eq

instance Show Arith where
  showsPrec _ (Num n) = shows n
  showsPrec d (Add a b) = showParen (d > 6) (showsPrec 6 a . showString " + " . showsPrec 7 b)
  showsPrec d (Mul a b) = showParen (d > 7) (showsPrec 7 a . showString " * " . showsPrec 8 b)

instance Read Arith where
  readPrec = parens $
    prec 6 (do a <- step readPrec; Symbol "+" <- lexP; b <- readPrec; pure (Add a b))
    +++
    prec 7 (do a <- step readPrec; Symbol "*" <- lexP; b <- readPrec; pure (Mul a b))
    +++
    (Num <$> readPrec)

main :: IO ()
main = do
  let e1 = Mul (Add (Num 1) (Num 2)) (Add (Num 3) (Mul (Num 4) (Num 5)))
      s1 = show e1
  putStrLn s1
  print (readMaybe s1 :: Maybe Arith)
  print ((readMaybe s1 :: Maybe Arith) == Just e1)
  print (readEither "123" :: Either String Int, readEither "abc" :: Either String Int)
