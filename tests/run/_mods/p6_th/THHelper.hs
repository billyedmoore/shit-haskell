{-# LANGUAGE TemplateHaskell #-}
module THHelper
  ( genHelper
  , recordTag
  , readTags
  , ReifyTarget(..)
  , reifySummary
  , litQQ
  , typedMul
  ) where
import Data.Typeable (Typeable)
import Language.Haskell.TH
import Language.Haskell.TH.Quote
import Language.Haskell.TH.Syntax

data ReifyTarget a = RTCon a | RTNone deriving Show

genHelper :: Q [Dec]
genHelper = do
  helperName <- newName "p6AddedHelper"
  addTopDecls
    [ SigD helperName (ArrowT `AppT` ConT ''Int `AppT` ConT ''Int)
    , FunD helperName [Clause [VarP (mkName "x")] (NormalB (InfixE (Just (VarE (mkName "x"))) (VarE '(+)) (Just (LitE (IntegerL 100))))) []]
    ]
  let mainHelper = mkName "p6UseAdded"
  pure
    [ SigD mainHelper (ArrowT `AppT` ConT ''Int `AppT` ConT ''Int)
    , FunD mainHelper [Clause [VarP (mkName "y")] (NormalB (AppE (VarE helperName) (VarE (mkName "y")))) []]
    ]

newtype TagState = TagState [String] deriving Typeable

recordTag :: String -> Q Exp
recordTag s = do
  prev <- getQ :: Q (Maybe TagState)
  let next = case prev of Nothing -> TagState [s]; Just (TagState xs) -> TagState (xs ++ [s])
  putQ next
  [| s |]

readTags :: Q Exp
readTags = do
  st <- getQ :: Q (Maybe TagState)
  let xs = case st of Nothing -> []; Just (TagState ys) -> ys
  [| xs |]

reifySummary :: Name -> Q Exp
reifySummary n = do
  info <- reify n
  roles <- reifyRoles n
  let tag = case info of
        TyConI _ -> "TyConI"
        _        -> "Other"
      rs = map show roles
  [| (tag, rs) |]

litQQ :: QuasiQuoter
litQQ = QuasiQuoter
  { quoteExp  = \s -> [| length s |]
  , quotePat  = \s -> pure (LitP (IntegerL (fromIntegral (length s))))
  , quoteType = \_ -> [t| Int |]
  , quoteDec  = \s -> do
      let nm = mkName (filter (/= ' ') s)
      pure [FunD nm [Clause [] (NormalB (LitE (IntegerL 777))) []]]
  }

typedMul :: Int -> Code Q (Int -> Int)
typedMul k = [|| \x -> x * k ||]
