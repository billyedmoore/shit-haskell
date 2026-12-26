{-# LANGUAGE NoFieldSelectors #-}
module Main where
data User = User { userName :: String }
main :: IO ()
main = putStrLn (userName (User "alice"))
