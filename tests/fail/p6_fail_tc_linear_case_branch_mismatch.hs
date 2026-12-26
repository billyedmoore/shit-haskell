{-# LANGUAGE LinearTypes #-}
module Main where
bad :: Bool -> a %1 -> Maybe a
bad b x = case b of
  True -> Just x
  False -> Nothing
main :: IO ()
main = pure ()
