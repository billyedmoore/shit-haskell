-- Bindings forced only after an exception is thrown, or after `exitWith` inside `when`, are not
-- evaluated before the effect (each `y` diverges).
import Control.Exception
import Control.Monad
import System.Exit

one :: Int
one = 1
{-# NOINLINE one #-}

check :: Int -> IO ()
check n = when (n > 0) (throwIO (userError ("n = " ++ show n)))
{-# NOINLINE check #-}

thrown :: IO ()
thrown = do
  let y = length [one ..]
  check (one + 1)
  y `seq` print y
{-# NOINLINE thrown #-}

main :: IO ()
main = do
  r <- try thrown
  putStrLn (either (\e -> "caught: " ++ show (e :: IOException)) (const "no exception") r)
  let y = length [one ..]
  when (one + 2 > 0) (exitWith (ExitFailure (one + 2)))
  y `seq` print y
