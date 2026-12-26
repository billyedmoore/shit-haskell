module Main where

{-# INLINE CONLIKE wrap #-}
wrap :: a -> [a]
wrap x = [x]

{-# NOINLINE [1] unwrap #-}
unwrap :: [a] -> a
unwrap (x:_) = x
unwrap [] = error "empty"

{-# RULES "unwrap/wrap" forall x. unwrap (wrap x) = x #-}

main :: IO ()
main = do
  print (unwrap (wrap (42 :: Int)))
  putStrLn (unwrap (wrap "hello"))
