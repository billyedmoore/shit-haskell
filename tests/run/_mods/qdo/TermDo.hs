-- Minimal QualifiedDo module (like Ormolu.Terminal.QualifiedDo) exporting ONLY
-- `(>>)` and `(>>=)` on a custom non-Monad type (no `Monad`, no `fail`).
module TermDo
  ( Term (..),
    put,
    bold,
    newline,
    yield,
    (>>),
    (>>=),
  )
where

import qualified Prelude as P

newtype Term a = Term {runTerm :: (P.String, a)}

put :: P.String -> Term ()
put s = Term (s, ())

bold :: Term a -> Term a
bold (Term (s, a)) = Term ("<b>" P.++ s P.++ "</b>", a)

newline :: Term ()
newline = Term ("\n", ())

yield :: a -> Term a
yield x = Term ("", x)

(>>) :: Term a -> Term b -> Term b
Term (s1, _) >> Term (s2, b) = Term (s1 P.++ s2, b)

(>>=) :: Term a -> (a -> Term b) -> Term b
Term (s1, a) >>= f =
  let Term (s2, b) = f a
   in Term (s1 P.++ s2, b)
