{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- A callback's argument is evaluated only after an IO action that raises first, even when the
-- action answers an unboxed triple (the IO step must be recognised for every tuple size).
import Control.Exception (catch, IOException)
import GHC.Exts
import GHC.IO (IO(..))

{-# NOINLINE before #-}
before :: State# RealWorld -> (# State# RealWorld, (), () #)
before s = case (case ioError (userError "first") :: IO () of IO a -> a s) of
  (# s', r #) -> (# s', r, () #)

{-# NOINLINE cb #-}
cb :: Int -> IO Int
cb x = IO $ \s -> case before s of
  (# s', _, _ #) -> x `seq` (# s', 1 #)

{-# NOINLINE call #-}
call :: (Int -> IO Int) -> Int -> IO Int
call f n = IO $ \s -> case f (error (show n)) of IO a -> a s

main :: IO ()
main = catch (call cb 5 >>= print) handler
  where handler :: IOException -> IO ()
        handler _ = putStrLn "7"
