module Main where
import Text.Show (showListWith)

data Expr = Num Int | Add Expr Expr

instance Show Expr where
  showsPrec _ (Num n)   = shows n
  showsPrec d (Add a b) = showParen (d > 6) (showsPrec 6 a . showString " + " . showsPrec 7 b)

main :: IO ()
main = do
  let e = Add (Num 1) (Add (Num 2) (Num 3))
  print e
  putStrLn (showsPrec 7 e "")
  putStrLn (showListWith shows [1, 2, 3 :: Int] "")
  print (show "a\nb\t\"\\\0\x03b1")
  print (show '\n', show '\'', show '\\')
