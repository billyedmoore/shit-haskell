{-# LANGUAGE TemplateHaskell, QuasiQuotes #-}
module Main where

import THTyped
import Language.Haskell.TH.Syntax (lift)

defaultCfg :: Config
defaultCfg = $(lift (Config "svc" 8080 [True, False, True]))

pow5 :: Int -> Int
pow5 x = $$(powerCode 5 [|| x ||])

$(genAddHelper "generatedAdd")

main :: IO ()
main = do
  print defaultCfg
  print (pow5 2, pow5 3)
  print (generatedAdd 4 2)
  let p = [pairQQ| 12, 34 |] :: (Int, Int)
  case p of
    [pairQQ| left, right |] -> print (left + right, p)
