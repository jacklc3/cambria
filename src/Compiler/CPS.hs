{-# LANGUAGE LambdaCase #-}

-- Every computation is translated under two Scheme variables: k, the pure continuation up to the
-- nearest handler, and mk, the handler frames beyond it, innermost first. Each frame pairs a handler
-- with the pure continuation outside it, so the interpreter's frame list is k followed by mk.
module Compiler.CPS (program) where

import qualified Data.Map as Map

import Syntax.Core (Ground(..), Side(..))
import Primitives (aliases, primitives)
import Compiler.IR
import Compiler.Scheme

k, mk :: SExpr
k  = Atom "k"
mk = Atom "mk"

comp :: Comp -> SExpr
comp = \case
  Return v      -> List [k, value v, mk]
  Perform op v  -> call "cb-perform" [sym op, value v, k, mk]
  Do x c1 c2    -> let1 [(k, lambda [var x, mk] (comp c2))] (comp c1)
  If v c1 c2    -> List [Atom "if", value v, comp c1, comp c2]
  Case v x1 c1 x2 c2 ->
    let s = Atom "s"
    in  let1 [(s, value v)] $ List
          [ Atom "if", call "cb-inl?" [s]
          , let1 [(var x1, call "cb-inl-value" [s])] (comp c1)
          , let1 [(var x2, call "cb-inr-value" [s])] (comp c2) ]
  App f v       -> call "cb-apply" [value f, value v, k, mk]
  -- The handled computation starts a new segment; cb-return runs the return clause when it ends.
  Handle h c    -> let1 [(mk, call "cb-install" [value h, k, mk]), (k, Atom "cb-return")] (comp c)

value :: Value -> SExpr
value = \case
  Lit g       -> ground g
  Var x       -> var x
  Fun x c     -> lambda [var x, k, mk] (comp c)
  Rec f x c   -> List [Atom "letrec", List [List [var f, lambda [var x, k, mk] (comp c)]], var f]
  Handler h   -> call "make-cb-handler"
    [ str (text h)
    , let (x, c) = retClause h in lambda [var x, k, mk] (comp c)
    , call "list" [ call "cons" [sym op, lambda [var x, contVar x r, k, mk] (comp c)]
                  | OpClause op x r c <- opClauses h ]
    , maybe (Atom "#f") (\(x, c) -> lambda [var x, k, mk] (comp c)) (finClause h) ]
  where
    -- When both clause variables have the same name the argument shadows the continuation.
    contVar x r
      | x == r    = Atom "shadowed-k"
      | otherwise = var r

ground :: Ground Value -> SExpr
ground = \case
  GInt i        -> Atom (show i)
  GDouble d     -> Atom (double d)
  GBool b       -> Atom (if b then "#t" else "#f")
  GString s     -> str s
  GUnit         -> Atom "cb-unit"
  GPair a b     -> call "make-cb-pair" [value a, value b]
  GEither L v   -> call "make-cb-inl" [value v]
  GEither R v   -> call "make-cb-inr" [value v]
  where
    double d
      | isNaN d      = "+nan.0"
      | isInfinite d = if d > 0 then "+inf.0" else "-inf.0"
      | otherwise    = show d

-- The free variables of an elaborated program are primitives or their aliases.
program :: Comp -> String -> String
program c ty = unlines $
  [ render (List [Atom "define", var x, call "cb-primitive" [str p]])
  | (x, p) <- [ (p, p) | p <- Map.keys primitives ] ++ Map.toList aliases ]
  ++ [ render (call "cb-run" [lambda [k, mk] (comp c), str ty]) ]
