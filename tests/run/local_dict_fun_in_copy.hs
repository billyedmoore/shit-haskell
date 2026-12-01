{-# LANGUAGE NoMonomorphismRestriction #-}
-- Local overloaded functions whose dictionary is the enclosing function's: once the enclosing
-- function is specialised, the local one is too (its recursive calls pass the dictionary back).
import Control.Monad.State
import Data.IORef

-- A `where` function with its own `Monad m =>` signature, recursive, called once from outside.
countDown :: Monad m => (Int -> m ()) -> Int -> m Int
countDown tick n = loop tick n 0
  where
    loop :: Monad k => (Int -> k ()) -> Int -> Int -> k Int
    loop _ 0 acc = return acc
    loop t k acc = t k >> loop t (k - 1) (acc + k)

-- Generalised under NoMonomorphismRestriction, without a signature, over a transformer stack.
sumState :: Monad m => [Int] -> StateT Int m Int
sumState xs = go xs >> get
  where
    go [] = return ()
    go (y:ys) = modify (+ y) >> go ys

-- Called from outside at two different dictionaries: stays generic, still correct.
both :: (Monad m, Monad n) => m Int -> n Int -> (m Int, n Int)
both a b = (twice a, twice b)
  where
    twice :: Monad k => k Int -> k Int
    twice x = x >>= \v -> return (v * 2)

-- Laziness: the local function is never forced past the first element.
firstOf :: Monad m => [Int] -> m Int
firstOf xs = pick xs
  where
    pick :: Monad m => [Int] -> m Int
    pick (y:_) = return y
    pick [] = error "empty"

main :: IO ()
main = do
  ref <- newIORef []
  r <- countDown (\k -> modifyIORef ref (k :)) 5
  ticks <- readIORef ref
  print (r, ticks)
  print (runState (countDown (\k -> modify (+ k)) 10) 100)
  print (runState (sumState [1 .. 1000]) 0)
  s <- evalStateT (sumState [1, 2, 3]) 10
  print s
  let (p, q) = both (Just 4) [1, 2, 3 :: Int]
  print (p, q)
  print =<< firstOf (7 : undefined)
