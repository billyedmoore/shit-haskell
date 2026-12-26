{-# LANGUAGE DuplicateRecordFields #-}
module ModB (Post(..)) where
data Post = Post { idNum :: Int, title :: String, likes :: Int } deriving Show
