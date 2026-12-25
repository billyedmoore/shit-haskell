{-# LANGUAGE BangPatterns #-}
module Main where

-- 16-constructor bytecode instruction set (> 8 tags)
data Op
  = Push !Int
  | Pop
  | Dup
  | Swap
  | Add
  | Sub
  | Mul
  | Neg
  | Mod
  | Load !Int
  | Store !Int
  | Jmp !Int
  | Jz !Int
  | Jnz !Int
  | CmpLt
  | Halt
  deriving (Eq, Show)

readMem :: Int -> [(Int, Int)] -> Int
readMem k [] = 0
readMem k ((i, v) : rest)
  | k == i    = v
  | otherwise = readMem k rest

writeMem :: Int -> Int -> [(Int, Int)] -> [(Int, Int)]
writeMem k v [] = [(k, v)]
writeMem k v ((i, old) : rest)
  | k == i    = (i, v) : rest
  | otherwise = (i, old) : writeMem k v rest

{-# NOINLINE runVM #-}
runVM :: [Op] -> (Int, [Int], [(Int, Int)])
runVM prog = go 0 0 [] []
  where
    len = length prog
    go !steps !pc !stk !mem
      | pc < 0 || pc >= len = (steps, stk, mem)
      | otherwise = case prog !! pc of
          Push n  -> go (steps + 1) (pc + 1) (n : stk) mem
          Pop     -> case stk of (_ : xs) -> go (steps + 1) (pc + 1) xs mem; _ -> (steps, stk, mem)
          Dup     -> case stk of (x : xs) -> go (steps + 1) (pc + 1) (x : x : xs) mem; _ -> (steps, stk, mem)
          Swap    -> case stk of (a : b : xs) -> go (steps + 1) (pc + 1) (b : a : xs) mem; _ -> (steps, stk, mem)
          Add     -> case stk of (b : a : xs) -> go (steps + 1) (pc + 1) ((a + b) : xs) mem; _ -> (steps, stk, mem)
          Sub     -> case stk of (b : a : xs) -> go (steps + 1) (pc + 1) ((a - b) : xs) mem; _ -> (steps, stk, mem)
          Mul     -> case stk of (b : a : xs) -> go (steps + 1) (pc + 1) ((a * b) : xs) mem; _ -> (steps, stk, mem)
          Neg     -> case stk of (a : xs) -> go (steps + 1) (pc + 1) (negate a : xs) mem; _ -> (steps, stk, mem)
          Mod     -> case stk of (b : a : xs) -> go (steps + 1) (pc + 1) ((a `mod` b) : xs) mem; _ -> (steps, stk, mem)
          Load r  -> go (steps + 1) (pc + 1) (readMem r mem : stk) mem
          Store r -> case stk of (v : xs) -> go (steps + 1) (pc + 1) xs (writeMem r v mem); _ -> (steps, stk, mem)
          Jmp t   -> go (steps + 1) t stk mem
          Jz t    -> case stk of (v : xs) -> go (steps + 1) (if v == 0 then t else pc + 1) xs mem; _ -> (steps, stk, mem)
          Jnz t   -> case stk of (v : xs) -> go (steps + 1) (if v /= 0 then t else pc + 1) xs mem; _ -> (steps, stk, mem)
          CmpLt   -> case stk of (b : a : xs) -> go (steps + 1) (pc + 1) ((if a < b then 1 else 0) : xs) mem; _ -> (steps, stk, mem)
          Halt    -> (steps + 1, stk, mem)

-- Program computing sum_{i=1}^{15} ((i*i + 3) mod 17) using all 16 ops (> 250 VM steps)
sampleProg :: [Op]
sampleProg =
  [ Push 0        -- 0: acc = 0
  , Store 0       -- 1
  , Push 1        -- 2: i = 1
  , Store 1       -- 3
  -- loop header (pc = 4):
  , Load 1        -- 4: push i
  , Push 16       -- 5: push 16
  , CmpLt         -- 6: i < 16
  , Jz 26         -- 7: if not, jump to epilogue
  , Load 1        -- 8: push i
  , Dup           -- 9: i, i
  , Mul           -- 10: i*i
  , Push 3        -- 11
  , Add           -- 12: i*i + 3
  , Push 17       -- 13
  , Mod           -- 14: (i*i + 3) mod 17
  , Load 0        -- 15: acc
  , Swap          -- 16: swap top two
  , Add           -- 17: acc + term
  , Store 0       -- 18: acc = ...
  , Load 1        -- 19: i
  , Push (-1)     -- 20
  , Neg           -- 21: +1
  , Add           -- 22: i + 1
  , Store 1       -- 23
  , Push 1        -- 24
  , Jnz 4         -- 25: loop back
  -- epilogue (pc = 26):
  , Load 0        -- 26: final acc
  , Push 999      -- 27: junk
  , Pop           -- 28: pop junk
  , Push 5        -- 29
  , Sub           -- 30: acc - 5
  , Jmp 32        -- 31
  , Halt          -- 32
  ]

main :: IO ()
main = do
  let (steps, stk, mem) = runVM sampleProg
  print steps
  print stk
  print mem
