import Control.Monad.Trans.State.Strict

f :: Monad m => Int -> m Int
f 0 = pure 7
f n = evalStateT (f (n - 1)) ()

main :: IO ()
main = f 1 >>= print
