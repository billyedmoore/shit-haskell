-- The phase-0 rule sees the partial call with two of f's three source arguments.
{-# INLINE [0] f #-}
f :: Int -> Int -> Int -> Int
f a b c = a * b + c

{-# NOINLINE observe #-}
observe :: (Int -> Int) -> Int
observe _ = 1

{-# RULES "observe/partial" [0] forall a b. observe (f a b) = 2 #-}

main :: IO ()
main = print (observe (f 3 4))
