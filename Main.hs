{-# LANGUAGE DeriveFunctor, DeriveFoldable, DeriveTraversable, LambdaCase #-}
-- Recursion schemes demo: a tiny arithmetic language.
-- Build & run:  ghc Main.hs && ./Main
-- Needs packages recursion-schemes and data-fix (cabal install --lib recursion-schemes data-fix).
module Main where

import Data.Fix (Fix (..))
import Data.Functor.Foldable (cata, ana, hylo, para)
import qualified Data.Map as M
import qualified Data.Set as S

------------------------------------------------------------------------
-- 1. The base functor: ONE layer of an expression, recursion replaced by r
------------------------------------------------------------------------

data ExprF r
  = LitF Int
  | VarF String
  | AddF r r
  | MulF r r
  | NegF r
  deriving (Show, Functor, Foldable, Traversable)

-- Tying the knot: Expr is the fixed point of ExprF (the initial ExprF-algebra).
type Expr = Fix ExprF

-- Smart constructors so writing expressions is pleasant.
lit :: Int -> Expr
lit = Fix . LitF

var :: String -> Expr
var = Fix . VarF

add, mul :: Expr -> Expr -> Expr
add a b = Fix (AddF a b)
mul a b = Fix (MulF a b)

neg :: Expr -> Expr
neg = Fix . NegF

------------------------------------------------------------------------
-- 2. Catamorphisms (folds): give an algebra  ExprF a -> a,  get  Expr -> a
------------------------------------------------------------------------

type Env = M.Map String Int

-- Evaluation. Children are ALREADY evaluated when the algebra sees them.
eval :: Env -> Expr -> Maybe Int
eval env = cata $ \case
  LitF n   -> Just n
  VarF x   -> M.lookup x env
  AddF a b -> (+) <$> a <*> b
  MulF a b -> (*) <$> a <*> b
  NegF a   -> negate <$> a

-- Pretty printing (fully parenthesised).
pretty :: Expr -> String
pretty = cata $ \case
  LitF n   -> show n
  VarF x   -> x
  AddF a b -> "(" ++ a ++ " + " ++ b ++ ")"
  MulF a b -> "(" ++ a ++ " * " ++ b ++ ")"
  NegF a   -> "-" ++ a

-- Size and depth: generic thanks to Foldable on ExprF.
size :: Expr -> Int
size = cata $ \layer -> 1 + sum layer

depth :: Expr -> Int
depth = cata $ \layer -> 1 + foldr max 0 layer

-- Free variables.
freeVars :: Expr -> S.Set String
freeVars = cata $ \case
  VarF x -> S.singleton x
  layer  -> foldr S.union S.empty layer

-- Simplifier: an algebra that rebuilds the tree bottom-up.
-- Because children are simplified first, one pass is enough for these rules.
simplify :: Expr -> Expr
simplify = cata $ \case
  AddF (Fix (LitF a)) (Fix (LitF b)) -> lit (a + b)   -- constant folding
  MulF (Fix (LitF a)) (Fix (LitF b)) -> lit (a * b)
  AddF (Fix (LitF 0)) e              -> e             -- 0 + e = e
  AddF e (Fix (LitF 0))              -> e
  MulF (Fix (LitF 1)) e              -> e             -- 1 * e = e
  MulF e (Fix (LitF 1))              -> e
  MulF (Fix (LitF 0)) _              -> lit 0         -- 0 * e = 0
  MulF _ (Fix (LitF 0))              -> lit 0
  NegF (Fix (NegF e))                -> e             -- --e = e
  NegF (Fix (LitF n))                -> lit (negate n)
  layer                              -> Fix layer

------------------------------------------------------------------------
-- 3. Paramorphism: algebra also sees the ORIGINAL subterms
------------------------------------------------------------------------

-- Print the expression, marking every subterm that 'simplify' would change.
-- Needs the original child (fst) as well as the folded result (snd).
annotate :: Expr -> String
annotate = para $ \case
  LitF n   -> show n
  VarF x   -> x
  NegF (_, s) -> "-" ++ s
  AddF (l, sl) (r, sr) -> mark (add l r) ("(" ++ sl ++ " + " ++ sr ++ ")")
  MulF (l, sl) (r, sr) -> mark (mul l r) ("(" ++ sl ++ " * " ++ sr ++ ")")
  where
    mark e s = if size (simplify e) < size e then "[" ++ s ++ "]" else s

------------------------------------------------------------------------
-- 4. Anamorphism (unfold): give a coalgebra  s -> ExprF s,  get  s -> Expr
------------------------------------------------------------------------

-- Seed = (remaining depth, pseudo-random number). Deterministic, no IO needed.
genExpr :: Int -> Int -> Expr
genExpr d seed = ana coalg (d, seed)
  where
    coalg (0, s) = if even (hi s) then LitF (hi s `mod` 5) else VarF (["x", "y"] !! (hi s `div` 2 `mod` 2))
    coalg (n, s) = case hi s `mod` 4 of
      0 -> AddF (n - 1, next s) (n - 1, next (next s))
      1 -> MulF (n - 1, next s) (n - 1, next (next s))
      2 -> NegF (n - 1, next s)
      _ -> coalg (0, s)
    next s = (s * 1103515245 + 12345) `mod` 2147483648
    hi s   = s `div` 65536   -- low bits of this generator are poor

------------------------------------------------------------------------
-- 5. Hylomorphism: unfold then fold, without building the middle tree
------------------------------------------------------------------------

data TreeF a r = Empty | Leaf a | Node r r
  deriving Functor

-- Merge sort = split the list into a tree (coalgebra) + merge back up (algebra).
mergeSort :: Ord a => [a] -> [a]
mergeSort = hylo merge split
  where
    split []  = Empty
    split [x] = Leaf x
    split xs  = let (l, r) = splitAt (length xs `div` 2) xs in Node l r

    merge Empty      = []
    merge (Leaf x)   = [x]
    merge (Node l r) = go l r
    go [] ys = ys
    go xs [] = xs
    go (x : xs) (y : ys)
      | x <= y    = x : go xs (y : ys)
      | otherwise = y : go (x : xs) ys

------------------------------------------------------------------------
-- Demo
------------------------------------------------------------------------

main :: IO ()
main = do
  let e   = add (mul (lit 1) (var "x")) (add (lit 2) (lit 3))
      env = M.fromList [("x", 10), ("y", 4)]

  putStrLn "== Catamorphisms =="
  putStrLn $ "expr       : " ++ pretty e
  putStrLn $ "eval       : " ++ show (eval env e)
  putStrLn $ "eval (no x): " ++ show (eval M.empty e)
  putStrLn $ "size/depth : " ++ show (size e, depth e)
  putStrLn $ "free vars  : " ++ show (S.toList (freeVars e))
  putStrLn $ "simplified : " ++ pretty (simplify e)

  putStrLn "\n== Paramorphism =="
  putStrLn $ "annotated  : " ++ annotate e

  putStrLn "\n== Anamorphism =="
  let g = genExpr 4 42
  putStrLn $ "generated  : " ++ pretty g
  putStrLn $ "simplified : " ++ pretty (simplify g)
  putStrLn $ "eval       : " ++ show (eval env g)
  putStrLn $ "same value after simplify? "
    ++ show (eval env g == eval env (simplify g))

  putStrLn "\n== Hylomorphism =="
  putStrLn $ "mergeSort  : " ++ show (mergeSort [5, 3, 9, 1, 4, 8, 2 :: Int])
