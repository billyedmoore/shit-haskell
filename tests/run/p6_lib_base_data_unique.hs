module Main where
import Data.Unique

main :: IO ()
main = do
  u1 <- newUnique
  u2 <- newUnique
  u3 <- newUnique
  print (u1 == u1, u1 /= u2, u2 /= u3, u1 < u2, u2 < u3, u1 < u3)
  print (hashUnique u1 == hashUnique u1)
