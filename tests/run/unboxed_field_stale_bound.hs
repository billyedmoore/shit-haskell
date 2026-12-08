-- Two cases on the same unboxed-strict-field constructor, one nested in the other's
-- fall-through branch: the native code generator must not carry the outer field's
-- proved bound (`l > 0`) over to the inner field that reuses the same raw slot.
-- Found through cabal-gild's `Chunk` semigroup printing `library ` with a trailing space.
data B = B !Int

nul :: B -> Bool
nul (B l) = l <= 0
{-# INLINE nul #-}

app :: B -> B -> Int
app x y = if nul x then 1 else if nul y then 2 else 3
{-# NOINLINE app #-}

data C = C Bool Int Bool deriving Show

nulC :: C -> Bool
nulC (C _ l _) = l <= 0

joinC :: C -> C -> C
joinC x@(C bx lx _) y@(C _ ly ay)
  | nulC x = y
  | nulC y = x
  | otherwise = C bx (lx + ly) ay
{-# NOINLINE joinC #-}

main :: IO ()
main = do
  print (app (B 1) (B 0))
  print (app (B 0) (B 0))
  print (app (B 1) (B 1))
  print (app (B 5) (B (-3)))
  print (joinC (C False 7 True) (C True 0 False))
  print (joinC (C False 7 True) (C True 2 False))
