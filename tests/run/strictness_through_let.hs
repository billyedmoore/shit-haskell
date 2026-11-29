-- Demand flows through local bindings: a binding the body certainly evaluates (here through
-- the strict functions it is passed to) is evaluated first instead of allocated, and the
-- variables its right-hand side evaluates are strict too. Bindings used on one path only, in a
-- lazy field, or before a user error stay lazy.
import Control.Exception

step :: Int -> Int -> Int
step a b = if a > 0 then a + b else b - a
{-# NOINLINE step #-}

-- `acc` is strict through `y`: no chain of thunks builds up.
loop :: Int -> [Int] -> Int
loop acc [] = acc
loop acc (x : xs) = let y = acc * 3 + x in if x > 5 then loop (step y x `mod` 1000003) xs else loop (step y 1) xs
{-# NOINLINE loop #-}

-- `y` is only needed when `c` holds.
onePath :: Bool -> Int -> Int
onePath c x = let y = x `div` 0 in if c then y else x
{-# NOINLINE onePath #-}

-- `y` goes into a lazy field.
inField :: Int -> (Int, Int)
inField x = let y = x `div` 0 in (x, y)
{-# NOINLINE inField #-}

-- The user's error is raised before `y` would be needed.
beforeError :: Bool -> Int -> Int
beforeError c x = let y = error "y forced" + x in if c then y + 1 else error "c is False"
{-# NOINLINE beforeError #-}

-- `k` ignores its second argument: an undefined binding passed to it is never evaluated.
k :: Int -> Int -> Int
k a _ = a
{-# NOINLINE k #-}

ignored :: Int -> Int
ignored x = let y = undefined in k x y
{-# NOINLINE ignored #-}

-- A pair accumulator through a binding: the pair is forced, its fields stay lazy.
pairs :: (Int, Int) -> [Int] -> (Int, Int)
pairs p [] = p
pairs p (x : xs) = let q = case p of (a, b) -> (a + x, if x > 0 then b else error "unused") in pairs q xs
{-# NOINLINE pairs #-}

msg :: SomeException -> String
msg = takeWhile (/= '\n') . show

main :: IO ()
main = do
  print (loop 0 [1 .. 3000000])
  print (onePath False 7)
  print (fst (inField 8))
  r <- try (evaluate (beforeError False 1))
  putStrLn (either msg show r)
  print (ignored 9)
  print (fst (pairs (0, 0) [1 .. 100000]))
  print (take 3 (let ys = 1 : map (* 2) ys in ys :: [Int]))
