{-# LANGUAGE ScopedTypeVariables #-}
-- | Options pragmas in comments are documentation, not options (active's Haddock shows
-- how to use the she preprocessor):
--
-- > {-# OPTIONS_GHC -F -pgmF she #-}
{- {-# LANGUAGE CPP #-} -}
module Main where

{-# OPTIONS_GHC -F -pgmF no-such-preprocessor #-}

main :: IO ()
main = do
  let (x :: Int) = 41
  print (x + 1)
  -- #if is not a directive here: CPP is off.
