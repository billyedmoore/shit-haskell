{-# LANGUAGE QualifiedDo #-}
module Main where
import qualified QDoMod as Q

main :: IO ()
main = do
  let res = Q.do
        x <- (10, ["first"])
        (5, ["second"])
        Q.return (x * 3)
  print res
