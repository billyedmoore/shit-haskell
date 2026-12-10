-- An operator at the column of a case's alternatives ends them, `$` included (tomland's
-- PrefixTree): `case .. of { .. } $ rest`.
import Data.Char (toUpper)

tagged :: Maybe String -> [String] -> [String]
tagged ma xs = case ma of
    Just a  -> (:) a
    Nothing -> id
    $ map (map toUpper) xs

main :: IO ()
main = do
  print (tagged (Just "first") ["b", "c"])
  print (tagged Nothing ["d"])
