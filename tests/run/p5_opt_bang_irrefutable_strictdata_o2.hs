{-# LANGUAGE BangPatterns, StrictData #-}
module Main where

import Control.Exception (ErrorCall(..), try, evaluate)

data SRec = SRec { srStrict :: Int, srLazy :: ~Int }

{-# NOINLINE useLazyPat #-}
useLazyPat :: (Int, Int) -> Int
useLazyPat ~(a, _b) = const 10 a

{-# NOINLINE useBangPat #-}
useBangPat :: (Int, Int) -> Int
useBangPat (!a, _b) = a + 1

{-# NOINLINE lazyLet #-}
lazyLet :: Bool -> Int
lazyLet flag =
  let !x = if flag then 5 else error "strict-let"
      y  = error "lazy-let"
  in if flag then x else y

catchMsg :: a -> IO String
catchMsg v = do
  r <- try (evaluate v)
  pure $ case r of
    Left (ErrorCall m) -> "ERR:" ++ takeWhile (/= '\n') m
    Right _            -> "OK"

main :: IO ()
main = do
  let r1 = SRec 42 (error "lazy-field-ok")
  print (srStrict r1)
  print (useLazyPat (error "irrefutable-pair"))
  print (useBangPat (7, error "second-not-forced"))
  print (lazyLet True)
  e1 <- catchMsg (SRec (error "strict-data-field") 1)
  e2 <- catchMsg (useBangPat (error "bang-arg-outer"))
  e3 <- catchMsg (useBangPat (error "bang-arg-inner", 2))
  e4 <- catchMsg (lazyLet False)
  mapM_ putStrLn [e1, e2, e3, e4]
