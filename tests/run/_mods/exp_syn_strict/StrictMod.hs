{-# LANGUAGE Strict #-}
module StrictMod (strictLet, lazyOptOut, strictLam, lazyLam) where

strictLet :: Int -> Int
strictLet n =
  let x = error "strict-let" :: Int
  in n + 1

lazyOptOut :: Int -> Int
lazyOptOut n =
  let ~x = error "lazy-let" :: Int
  in n + 1

strictLam :: Int -> Int -> Int
strictLam _ y = y

lazyLam :: Int -> Int -> Int
lazyLam ~_ y = y
