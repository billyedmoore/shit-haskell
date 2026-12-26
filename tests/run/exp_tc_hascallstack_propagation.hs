{-# LANGUAGE FlexibleContexts #-}
module Main where
import GHC.Stack (HasCallStack, callStack, getCallStack, withFrozenCallStack)

leaf :: HasCallStack => [String]
leaf = map fst (getCallStack callStack)

mid :: HasCallStack => [String]
mid = leaf

frozenMid :: HasCallStack => [String]
frozenMid = withFrozenCallStack leaf

top :: [String]
top = mid

main :: IO ()
main = do
  print top
  print frozenMid
