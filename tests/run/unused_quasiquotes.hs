{-# LANGUAGE QuasiQuotes #-}
module Main (main) where

import QQ (str)
import qualified QQ as Q (shout)

main :: IO ()
main = do
  putStrLn [str|hello|]
  print [Q.shout|abc|]
