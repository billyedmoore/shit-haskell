-- An operator line at the alternatives' column ends the case (layout's parse-error(t) rule),
-- as tomland writes `case ma of Just a -> (:) x; Nothing -> id` followed by `$ rest`.
f :: Maybe Int -> [Int] -> [Int]
f ma xs = case ma of
    Just a  -> (:) a
    Nothing -> id
    $ map (* 2) xs

g :: Bool -> String
g b = case b of
    True -> "yes"
    False -> "no"
    ++ "!"

main :: IO ()
main = do
  print (f (Just 1) [2, 3], f Nothing [4])
  putStrLn (g True ++ g False)
