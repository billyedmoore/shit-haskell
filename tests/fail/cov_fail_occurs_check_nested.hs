module Main where
bad x = Just (x, bad x)
main :: IO ()
main = pure ()
