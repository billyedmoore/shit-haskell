{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH

$(pure [DataD [] (mkName "GenBox") [] Nothing [NormalC (mkName "GenBox") [(Bang NoSourceUnpackedness NoSourceStrictness, ConT ''Int)]] [DerivClause Nothing [ConT ''Show]]])

type GenPair = $( [t| (Int, String) |] )

extract :: (Int, Int) -> Int
extract $( [p| (a, b) |] ) = a * 10 + b

main :: IO ()
main = do
  let p :: GenPair
      p = (7, "ok")
  print (GenBox 5, p, extract (3, 4))
