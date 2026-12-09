{-# LANGUAGE PatternSynonyms, NamedFieldPuns #-}
-- A record pattern synonym whose fields are bound by an as-pattern and by puns inside nested
-- records (ghc-lib-parser's `pattern ModIface {mi_mod_info, mi_module, ..} <- PrivateModIface ..`).
data Info = Info { infoModule :: String, infoSig :: Maybe String } deriving Show

data Iface = PrivateIface { iInfo :: Info, iHash :: Int, iPublic :: Public } deriving Show

data Public = Public { pExports :: [String], pFix :: Int } deriving Show

pattern Iface :: Info -> String -> Maybe String -> Int -> [String] -> Int -> Iface
pattern Iface
  { mi_info
  , mi_module
  , mi_sig
  , mi_hash
  , mi_exports
  , mi_fix
  } <- PrivateIface
    { iInfo = mi_info@Info { infoModule = mi_module
                           , infoSig = mi_sig }
    , iHash = mi_hash
    , iPublic = Public { pExports = mi_exports, pFix = mi_fix }
    }

pattern J :: Maybe Int -> Maybe Int
pattern J x <- x@(Just _)

lazyArg :: Maybe Int -> String
lazyArg m = case m of
  J ~(Just y) -> "just " ++ show y
  _ -> "nothing"

main :: IO ()
main = do
  let i = PrivateIface (Info "M" Nothing) 7 (Public ["f"] 3)
  print (mi_info i, mi_module i, mi_sig i, mi_hash i, mi_exports i, mi_fix i)
  case i of
    Iface { mi_module, mi_hash } -> print (mi_module, mi_hash)
  let which x = case x of
        Iface { mi_info = Info "X" _ } -> "X"
        Iface { mi_info = Info m (Just s), mi_sig = Just t } -> m ++ s ++ t
        _ -> "other"
  mapM_ (putStrLn . which) [i, PrivateIface (Info "X" Nothing) 1 (Public [] 0), PrivateIface (Info "N" (Just "s")) 1 (Public [] 0)]
  putStrLn (lazyArg Nothing)
  putStrLn (lazyArg (Just 4))
