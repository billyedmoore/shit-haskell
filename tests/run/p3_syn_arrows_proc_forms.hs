{-# LANGUAGE Arrows #-}
module Main where
import Control.Arrow
import Control.Category (Category(..))
import Prelude hiding (id, (.))

-- Higher-order arrow combinator used with banana brackets `(| ... |)`.
withDouble :: Arrow a => a b Int -> a b Int
withDouble f = f >>> arr (* 2)

-- Arrow proc exercising `-<`, `let`, `if`, `case`, `(| ... |)`, and `-<<` (ArrowApply).
arrowDemo :: Int -> (Int, String, Int)
arrowDemo = proc n -> do
  let base = n + 1
  doubled <- (| withDouble (arr (+ 3) -< base) |)
  tag <- if even n
           then returnA -< "even"
           else returnA -< "odd"
  picked <- case n `mod` 3 of
              0 -> returnA -< 100
              1 -> returnA -< 200
              _ -> returnA -< 300
  dyn <- arr (+ n) -<< picked
  returnA -< (doubled, tag, dyn)

-- `rec` inside `proc` using ArrowLoop on `(->)`.
arrowRec :: Int -> (Int, Int)
arrowRec = proc n -> do
  rec a <- returnA -< n + 10
      b <- returnA -< a + 5
  returnA -< (a, b)

main :: IO ()
main = do
  mapM_ (print . arrowDemo) [0, 1, 2, 3]
  print (arrowRec 7)
