{-# LANGUAGE DuplicateRecordFields #-}
module ModA (User(..)) where
data User = User { idNum :: Int, title :: String } deriving Show
