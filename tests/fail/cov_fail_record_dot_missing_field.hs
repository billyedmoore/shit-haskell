{-# LANGUAGE OverloadedRecordDot #-}
module Main where
data User = User { uName :: String }
bad :: User -> Int
bad u = u.nonExistent
main :: IO ()
main = pure ()
