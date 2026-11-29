-- Overloaded code run at known dictionaries: a transformer stack over a polymorphic base
-- monad (as ShellCheck's parser is), run over IO and over Identity, mutual recursion through
-- the dictionary, and polymorphic recursion (a new dictionary at each call).
import Control.Monad
import Control.Monad.State
import Control.Monad.Reader
import Data.Functor.Identity

type M m = ReaderT Int (StateT Int m)

tick :: Monad m => M m ()
tick = do
  k <- ask
  modify' (+ k)

loop :: Monad m => Int -> M m Int
loop 0 = get
loop n = tick >> loop (n - 1)

evens, odds :: (MonadState [Int] m) => Int -> m ()
evens 0 = return ()
evens n = modify (n :) >> odds (n - 1)
odds 0 = return ()
odds n = evens (n - 1)

nested :: Show a => Int -> a -> String
nested 0 x = show x
nested n x = nested (n - 1) [x]

counter :: (MonadIO m, MonadState Int m) => Int -> m ()
counter 0 = return ()
counter n = do
  s <- get
  when (s `mod` 25000 == 0) (liftIO (print s))
  put (s + 1)
  counter (n - 1)

main :: IO ()
main = do
  r <- evalStateT (runReaderT (loop 100000) 3) 0
  print r
  print (runIdentity (evalStateT (runReaderT (loop 1000) 2) 5))
  print (execState (evens 9) [])
  putStrLn (nested 12 'x')
  execStateT (counter 100000) 0 >>= print
