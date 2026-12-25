module Main where

import Control.Concurrent
  ( Chan
  , forkIO
  , modifyMVar
  , modifyMVar_
  , newChan
  , newEmptyMVar
  , newMVar
  , putMVar
  , readChan
  , readMVar
  , takeMVar
  , withMVar
  , writeChan
  )

stage :: (Int -> Int) -> Chan (Maybe Int) -> Chan (Maybe Int) -> IO ()
stage f inp out = loop
  where
    loop = do
      mx <- readChan inp
      case mx of
        Nothing -> writeChan out Nothing
        Just x  -> writeChan out (Just (f x)) >> loop

main :: IO ()
main = do
  -- 3-stage deterministic producer -> double -> add3 -> consumer pipeline
  c1 <- newChan
  c2 <- newChan
  c3 <- newChan
  done <- newEmptyMVar

  _ <- forkIO (stage (* 2) c1 c2)
  _ <- forkIO (stage (+ 3) c2 c3)
  _ <- forkIO $ do
    let collect acc = do
          mx <- readChan c3
          case mx of
            Nothing -> putMVar done (reverse acc)
            Just v  -> collect (v : acc)
    collect []

  mapM_ (writeChan c1 . Just) [1 .. 10]
  writeChan c1 Nothing
  pipeRes <- takeMVar done
  print pipeRes

  -- modifyMVar, modifyMVar_, withMVar
  mv <- newMVar (10 :: Int)
  old <- modifyMVar mv (\x -> pure (x + 5, x))
  modifyMVar_ mv (\x -> pure (x * 4))
  seen <- withMVar mv (\x -> pure (x + 1))
  finalVal <- readMVar mv
  print (old, seen, finalVal)
