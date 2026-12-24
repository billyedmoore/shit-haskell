{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE MonoLocalBinds #-}
module Main where

import Data.IORef
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (lift)

-- Splice that exercises IORef identity (sameMutVar#) inside TH runIO
$(do
    r1 <- runIO (newIORef (1 :: Int))
    r2 <- runIO (newIORef (1 :: Int))
    let same = r1 == r1
        diff = r1 == r2
    [d| thRefCheck :: (Bool, Bool)
        thRefCheck = ($(lift same), $(lift diff)) |])

-- Local let binding after a TH declaration splice under MonoLocalBinds
-- (must not confuse local % vars with stale entries from earlier splice checking)
afterSplice :: Int -> (Int, String)
afterSplice n =
  let helper x = x + n
      msg = "val=" ++ show (helper 10)
  in (helper 5, msg)

main :: IO ()
main = do
  print thRefCheck
  print (afterSplice 3)
