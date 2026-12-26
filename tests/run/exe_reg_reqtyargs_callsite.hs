{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoRequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UndecidableInstances #-}
-- Regression test for danecheck (Dane/Scanner/DNS/Dane.hs) and css-parser
-- (CssParser/MonoPair.hs, CssParser/At/MediaQuery.hs):
-- calling functions/methods with `forall a ->` visible type parameters from a module
-- that does NOT enable `RequiredTypeArguments`, passing imported type-only constructors
-- (`T_a`, `T_ds`), local type-only constructors (`MonoPair`), and instance-scoped type
-- variables (`p`, `a`).
module Main where

import ReqTyDefs

data MonoPair a
  = EmptyPair
  | HalfPair a
  | FullPair a a

instance
  ( ShowSpaceBetween (MonoPair a) a
  , ShowParenthesis (MonoPair a) a
  , CssShow a
  ) => CssShow (MonoPair a) where
  toCssText = \case
    EmptyPair -> ""
    HalfPair x -> wrap (toCssText x)
    FullPair x y -> wrap (toCssText x ++ cssSpace (MonoPair a) a ++ toCssText y)
    where
      wrap s = left (MonoPair a) a ++ s ++ right (MonoPair a) a

data ParentTag = MkParentTag

newtype Not p a = Not a

instance (ShowParenthesis p a, CssShow a) => CssShow (Not p a) where
  toCssText (Not x) = "not " ++ left p a ++ toCssText x ++ right p a

instance CssShow Int where
  toCssText = show

instance ShowSpaceBetween (MonoPair Int) Int where
  cssSpace _ _ = ", "

instance ShowParenthesis (MonoPair Int) Int where
  left _ _ = "["
  right _ _ = "]"

instance ShowParenthesis ParentTag Int where
  left _ _ = "("
  right _ _ = ")"

main :: IO ()
main = do
  putStrLn (rawReply T_a "example.com")
  putStrLn (rawReply T_ds "example.org")
  putStrLn (toCssText (EmptyPair :: MonoPair Int))
  putStrLn (toCssText (HalfPair (1 :: Int)))
  putStrLn (toCssText (FullPair (2 :: Int) (3 :: Int)))
  putStrLn (toCssText (Not (42 :: Int) :: Not ParentTag Int))
