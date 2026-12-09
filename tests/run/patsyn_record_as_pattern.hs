{-# LANGUAGE PatternSynonyms, NamedFieldPuns #-}
-- A record pattern synonym whose fields are bound by as-patterns (ghc-lib-parser's ModIface).
data Info = Info { info_name :: String, info_n :: Int } deriving Show
data P = PrivateP { p_info :: Info, p_k :: Int }

pattern P :: Info -> String -> Int -> Int -> P
pattern P { pinfo, pname, pn, pk } <- PrivateP
  { p_info = pinfo@Info { info_name = pname, info_n = pn }
  , p_k = pk }

describe :: P -> String
describe (P (Info "x" _) _ n _) = "an x with " ++ show n
describe P { pinfo, pk } = show pinfo ++ " and " ++ show pk

main :: IO ()
main = do
  let v = PrivateP (Info "x" 3) 4
      w = PrivateP (Info "y" 5) 6
  print (pname v, pn v, pk v, info_n (pinfo v))
  mapM_ (putStrLn . describe) [v, w]
  case w of
    P { pname = "y", pn } -> print pn
    _ -> putStrLn "no"
