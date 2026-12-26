module Main where

import qualified Control.Monad.Trans.RWS.Lazy as RWSL
import qualified Control.Monad.Trans.RWS.Strict as RWSS

progStrict :: RWSS.RWS Int [String] Int Int
progStrict = do
  r0 <- RWSS.ask
  RWSS.tell ["init:" ++ show r0]
  s0 <- RWSS.get
  RWSS.put (s0 + r0)
  (r1, log1) <- RWSS.listen (RWSS.local (* 2) $ do
    r <- RWSS.ask
    RWSS.tell ["local:" ++ show r]
    RWSS.modify (+ r)
    pure r)
  RWSS.tell ["heard:" ++ show (length log1)]
  RWSS.pass $ do
    RWSS.tell ["filtered"]
    pure (r1, map ("!" ++))

progLazy :: RWSL.RWST Int [Int] Int Maybe Int
progLazy = do
  r <- RWSL.ask
  s <- RWSL.get
  RWSL.tell [r, s]
  RWSL.put (s + 1)
  pure (r + s)

main :: IO ()
main = do
  let resS = RWSS.runRWS progStrict 5 10
      resL = RWSL.runRWST progLazy 3 7
  print (resS, resL)
