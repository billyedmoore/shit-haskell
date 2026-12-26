module Main where
import Control.Monad.Reader

main :: IO ()
main = do
  let comp :: Reader (Int, String) (Int, String, Int)
      comp = do
        a <- asks fst
        b <- local (\(n, s) -> (n * 10, s ++ "!")) (do (n', s') <- ask; pure (n', s'))
        c <- asks fst
        pure (a, snd b, fst b + c)
  print (runReader comp (7, "hi"))
