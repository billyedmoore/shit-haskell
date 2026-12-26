{-# LANGUAGE PatternSynonyms #-}
module Main where
data NoEq = NoEq
pattern Same :: Eq a => a -> (a, a)
pattern Same x <- (x, y)
f :: (NoEq, NoEq) -> Bool
f (Same _) = True
f _ = False
main :: IO ()
main = print (f (NoEq, NoEq))
