{-# LANGUAGE MagicHash #-}
import Control.Exception (SomeException, evaluate, try)
import GHC.Exts

-- Regression test for Core identity simplification dropping unevaluated bottom
-- operands (`x -# x`, `xorI# x x`, `x *# 0#`, `andI# x 0#`, `orI# x (-1#)`, etc.).
{-# NOINLINE boomI# #-}
boomI# :: Int -> Int#
boomI# n = if n > 0 then error "boomI" else 7#

{-# NOINLINE boomW# #-}
boomW# :: Int -> Word#
boomW# n = if n > 0 then error "boomW" else 7##

catchInt :: Int -> IO String
catchInt x = do
  r <- try (evaluate x) :: IO (Either SomeException Int)
  pure (either (const "EXC") show r)

catchWord :: Word -> IO String
catchWord x = do
  r <- try (evaluate x) :: IO (Either SomeException Word)
  pure (either (const "EXC") show r)

main :: IO ()
main = do
  let n1 = 1
      n0 = 0
  let iSub n = let x = boomI# n in I# (x -# x)
      iXor n = let x = boomI# n in I# (xorI# x x)
      iMul n = let x = boomI# n in I# (x *# 0#)
      iAnd n = let x = boomI# n in I# (andI# x 0#)
      iOr  n = let x = boomI# n in I# (orI# x (-1#))
      wSub n = let x = boomW# n in W# (minusWord# x x)
      wXor n = let x = boomW# n in W# (xor# x x)
      wMul n = let x = boomW# n in W# (timesWord# x 0##)
      wAnd n = let x = boomW# n in W# (and# x 0##)
      wOr  n = let x = boomW# n in W# (or# x (not# 0##))
  mapM_ (\f -> catchInt (f n1) >>= putStrLn) [iSub, iXor, iMul, iAnd, iOr]
  mapM_ (\f -> catchInt (f n0) >>= putStrLn) [iSub, iXor, iMul, iAnd, iOr]
  mapM_ (\f -> catchWord (f n1) >>= putStrLn) [wSub, wXor, wMul, wAnd, wOr]
  mapM_ (\f -> catchWord (f n0) >>= putStrLn) [wSub, wXor, wMul, wAnd, wOr]
