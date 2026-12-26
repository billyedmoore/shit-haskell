module Main where

explicitInImplicit :: Int -> Int
explicitInImplicit x = let { a = x + 1; b = a * 2 } in a + b

emptyWhere :: Int -> Int
emptyWhere x = x + 1
  where

caseClosedByParen :: Maybe Int -> Int
caseClosedByParen m = (case m of Just v -> v; Nothing -> 0) + 10

nestedLetIn :: Int
nestedLetIn = let x = let y = 3 in y + 4 in x * 2

main :: IO ()
main = do
  print (explicitInImplicit 5)
  print (emptyWhere 9)
  print (caseClosedByParen (Just 7), caseClosedByParen Nothing)
  print nestedLetIn
