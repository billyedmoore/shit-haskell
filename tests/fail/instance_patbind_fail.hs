module Main where

data T = T

instance Eq T where
  ((==), (/=)) = (\_ _ -> True, \_ _ -> False)

main :: IO ()
main = print (T == T)
