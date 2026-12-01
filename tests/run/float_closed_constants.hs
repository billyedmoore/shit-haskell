-- Constants built from literals inside functions (a keyword table, a parsed pattern) are
-- built once, as GHC's full laziness does; the meaning is unchanged: laziness, errors in
-- untaken branches, and infinite structures behave as written.
import qualified Data.Map as M
import qualified Data.Set as S
import Control.Exception
import Data.Char (isDigit)

-- A compiled "pattern" from a string literal: a list of predicates.
data Pat = Lit Char | Digit | Any

compile :: String -> [Pat]
compile [] = []
compile ('\\' : 'd' : r) = Digit : compile r
compile ('.' : r) = Any : compile r
compile (c : r) = Lit c : compile r

matchPat :: [Pat] -> String -> Bool
matchPat [] _ = True
matchPat _ [] = False
matchPat (p : ps) (c : cs) = ok p && matchPat ps cs
  where
    ok (Lit x) = x == c
    ok Digit = isDigit c
    ok Any = True

isVersion :: String -> Bool
isVersion s = matchPat pat s
  where pat = compile "v\\d.\\d"

keyword :: String -> Maybe Int
keyword w = M.lookup w table
  where table = M.fromList (zip (words "if then else case of let in where do") [1 ..])

reserved :: String -> Bool
reserved w = w `S.member` S.fromList ["forall", "mdo", "rec", "proc"]

-- An error is raised only where the program forces it.
safeDiv :: Int -> Int -> Int
safeDiv _ 0 = length (show (error "never forced" :: Int)) * 0
safeDiv a b = a `div` b

-- An infinite structure from a literal is not floated (and still works lazily).
nth :: Int -> Int
nth n = [1 ..] !! n

firstWords :: Int -> [String]
firstWords n = take n (cycle (words "alpha beta gamma"))

main :: IO ()
main = do
  print (map isVersion ["v1.2", "v1x2", "x1.2", "v9-0"])
  print (map keyword ["if", "where", "foo", "do"])
  print (map reserved ["rec", "let", "proc"])
  print (sum [safeDiv x 3 | x <- [1 .. 100]])
  r <- try (evaluate (safeDiv 1 0))
  print (either (\e -> "caught: " ++ takeWhile (/= '\n') (show (e :: ErrorCall))) show r)
  print (map nth [0, 10, 1000])
  print (firstWords 7)
  print (length (filter isVersion ["v" ++ show (d `mod` 10) ++ "." ++ show d | d <- [1 .. 2000 :: Int]]))
