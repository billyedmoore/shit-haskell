module Main where

data Rec
  = RA { rx :: Int, ry :: Bool }
  | RB

updAs :: Rec -> Rec
updAs r@(RA{}) = r { rx = 99 }
updAs RB = RB

updCase :: Rec -> Rec
updCase r = case r of
  RA{} -> r { rx = 42 }
  RB -> RB

main :: IO ()
main = do
  case (updAs (RA 1 True), updCase (RA 2 False)) of
    (RA x1 y1, RA x2 y2) -> print (x1, y1, x2, y2)
    _ -> print (0 :: Int)
