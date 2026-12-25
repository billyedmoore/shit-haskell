{-# LANGUAGE MagicHash, TypeOperators, UnboxedSums, UnboxedTuples #-}
-- Regression test for:
-- 1. data-effects-core: infix type operator `#` (`type e # tag = Tagged tag e`)
--    alongside UnboxedTuples `(# ... #)`, UnboxedSums `(# ... | ... #)`, and MagicHash `Int#`.
-- 2. streamly-core: column-1 declaration pragmas (`DEPRECATED`, `INLINE`) followed by `;`
--    immediately after an indented `case` block closing the layout block, while non-decl
--    pragmas like `{-# UNPACK #-}` do not disrupt layout.
module Main where

import GHC.Exts (Int(..), Int#, (+#))

data Tagged tag e = Tagged e

type e # tag = Tagged tag e

data StrictBox = StrictBox
    {-# UNPACK #-} !Int
    {-# NOUNPACK #-} !Bool

unboxPair :: Int # Bool -> (# Int#, Bool #)
unboxPair (Tagged (I# n#)) = (# n# +# 1#, True #)

pickSum :: (# Int # Bool | Int # Char #) -> Int
pickSum s =
    case s of
        (# Tagged x | #) -> x
        (# | Tagged y #) -> y

wrapUnboxed :: (# Int#, Int# #) -> (# Int#, StrictBox #)
wrapUnboxed bar =
    case bar of
        (# s1#, n# #) -> (# s1#, StrictBox (I# n#) True #)

{-# DEPRECATED getMutableByteArray# "Please use getMutByteArray# instead." #-}; {-# INLINE getMutableByteArray# #-}; getMutableByteArray# = getMutByteArray#

getMutByteArray# :: Int# -> Int
getMutByteArray# n# = I# (n# +# 10#)

afterCaseInline :: Int -> Int
afterCaseInline x =
    case x of
        0 -> 100
        n -> n + 1

{-# INLINE aliasAfterCase #-}; aliasAfterCase = afterCaseInline

localLetPragma :: Int -> Int
localLetPragma x =
    let a = case x of
                0 -> 7
                n -> n * 2
        {-# INLINE b #-}; b = a + 3
    in b

main :: IO ()
main = do
    let v :: Int # Bool
        v = Tagged 41
    case unboxPair v of
        (# n#, ok #) -> print (I# n#, ok)
    print (pickSum (# Tagged 10 | #))
    print (pickSum (# | Tagged 20 #))
    case wrapUnboxed (# 1#, 99# #) of
        (# s#, StrictBox x flag #) -> print (I# s#, x, flag)
    print (getMutableByteArray# 5#)
    print (aliasAfterCase 0)
    print (aliasAfterCase 5)
    print (localLetPragma 0)
    print (localLetPragma 4)
