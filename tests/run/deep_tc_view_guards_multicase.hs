{-# LANGUAGE LambdaCase, MultiWayIf, NamedFieldPuns, PatternGuards, RecordWildCards, TupleSections, ViewPatterns #-}
module Main where

data Item = Item
  { iKey   :: String
  , iScore :: Int
  , iTags  :: [String]
  } deriving (Eq, Show)

classify :: Item -> String
classify Item { iKey, iScore, iTags = tags@(length -> nTags) }
  | Just firstTag <- case tags of { (t : _) -> Just t; [] -> Nothing }
  , iScore >= 80 = iKey ++ ":high:" ++ firstTag ++ ":" ++ show nTags
  | otherwise =
      if | iScore >= 50 -> iKey ++ ":mid:" ++ show nTags
         | iScore >= 20 -> iKey ++ ":low:" ++ show nTags
         | otherwise    -> iKey ++ ":min"

scoreWithWild :: Item -> (String, Int)
scoreWithWild Item {..} =
  let bonus = case iTags of
        []      -> 0
        (_ : _) -> length iTags * 5
  in (iKey, iScore + bonus)

tagAction :: Maybe Int -> String
tagAction = \case
  Nothing -> "none"
  Just n
    | n < 0     -> "neg"
    | n == 0    -> "zero"
    | otherwise -> "pos:" ++ show n

main :: IO ()
main = do
  let items =
        [ Item "a" 95 ["vip", "gold"]
        , Item "b" 60 ["std"]
        , Item "c" 25 []
        , Item "d" 5 ["x"]
        ]
  mapM_ (putStrLn . classify) items
  print (map scoreWithWild items)
  print (map tagAction [Nothing, Just (-2), Just 0, Just 7])
  print (map (, "fixed") [1, 2, 3 :: Int])
  print (map ("pre", , True) ['x', 'y'])
