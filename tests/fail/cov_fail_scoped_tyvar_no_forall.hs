{-# LANGUAGE ScopedTypeVariables #-}
module Main where
-- Without explicit `forall a.`, `a` in the body is NOT in scope!
bad :: a -> a
bad x = let y :: a
            y = x
        in y
main :: IO ()
main = pure ()
