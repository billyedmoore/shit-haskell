module Main where

-- Same name as type constructor and data constructor, plus field/var/tyvar
data Foo = Foo { foo :: Int } deriving Show

useFoo :: forall foo. (foo -> Foo) -> foo -> Foo
useFoo f x = f x

main :: IO ()
main = do
  let x = useFoo (\n -> Foo { foo = n + 1 }) (41 :: Int)
  print (x, foo x)
