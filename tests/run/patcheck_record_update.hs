module Main where

data Rec
  = RA { rx :: Int, ry :: Bool }
  | RB { ry :: Bool }
  | RC

data CompleteRec
  = CA { cx :: Int }
  | CB { cx :: Int, cy :: Bool }

partialUpd :: Rec -> Rec
partialUpd r = r { rx = 99 }

completeUpd :: CompleteRec -> CompleteRec
completeUpd r = r { cx = 42 }

main :: IO ()
main = do
  let r1 = partialUpd (RA 1 True)
  let r2 = completeUpd (CB 0 False)
  print (rx r1, cx r2)
