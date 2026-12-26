{-# LANGUAGE ImplicitParams, RankNTypes #-}
module Main where

import GHC.Stack (HasCallStack, callStack, getCallStack)

format :: (?prefix :: String, ?scale :: Int) => Int -> String
format n = ?prefix ++ ":" ++ show (n * ?scale)

withPrefix :: String -> ((?prefix :: String) => a) -> a
withPrefix p act = let ?prefix = p in act

nested :: (?prefix :: String, ?scale :: Int) => (String, String, String)
nested =
  let a = format 3
      b = let ?prefix = "INNER" in format 3
      c = let ?scale = 100 in format 3
  in (a, b, c)

callerName :: HasCallStack => String
callerName = case getCallStack callStack of
  ((fn, _):_) -> fn
  [] -> "none"

main :: IO ()
main = do
  let ?prefix = "OUTER"
      ?scale = 10
  print nested
  print (withPrefix "CUSTOM" (format 7))
  putStrLn callerName
