{-# LANGUAGE LambdaCase #-}

-- An effectful computation is translated under two Scheme variables: k, the pure continuation up to
-- the nearest handler, and mk, the elements of the continuation beyond it (see the prelude). A direct
-- computation is translated to an expression for its value.
module Compiler.CPS (program) where

import qualified Data.Map as Map
import qualified Data.Set as Set

import Syntax.Core (Ground(..), Op, Side(..))
import Primitives (aliases, inbuiltOps, primitives)
import Compiler.IR
import Compiler.Scheme

-- The index of each operation in the evidence vectors.
type Indices = Map.Map Op Int

k, mk :: SExpr
k  = Atom "k"
mk = Atom "mk"

comp :: Indices -> Comp -> SExpr
comp ix c@(Comp d s)
  | d = List [k, direct ix c, mk]
  | otherwise = case s of
      Return v      -> List [k, value ix v, mk]
      Perform o v   -> List [evidence ix o, value ix v, k, mk]
      Do x c1 c2
        | isDirect c1 -> let1 [(var x, direct ix c1)] (comp ix c2)
        | otherwise   -> let1 [(k, lambda [var x, mk] (comp ix c2))] (comp ix c1)
      If v c1 c2    -> List [Atom "if", value ix v, comp ix c1, comp ix c2]
      Case v x1 c1 x2 c2 -> caseOf ix v x1 (comp ix c1) x2 (comp ix c2)
      App f v       -> List [value ix f, value ix v, k, mk]
      -- The handled computation starts a new segment; cb-return runs the return clause when it ends.
      Handle h c'   -> let1 [(mk, call "cb-install" [value ix h, k, mk]), (k, Atom "cb-return")] (comp ix c')

evidence :: Indices -> Op -> SExpr
evidence ix o = call "vector-ref" [call "cb-elem-ev" [call "car" [mk]], Atom (show (ix Map.! o))]

-- An effectful computation in a direct position runs to its value under the pure evidence.
direct :: Indices -> Comp -> SExpr
direct ix c@(Comp d s)
  | not d = let1 [(k, Atom "cb-id"), (mk, Atom "cb-pure-mk")] (comp ix c)
  | otherwise = case s of
      Return v      -> value ix v
      Do x c1 c2    -> let1 [(var x, direct ix c1)] (direct ix c2)
      If v c1 c2    -> List [Atom "if", value ix v, direct ix c1, direct ix c2]
      Case v x1 c1 x2 c2 -> caseOf ix v x1 (direct ix c1) x2 (direct ix c2)
      App f v       -> List [value ix f, value ix v]
      Handle h c'   ->
        let1 [(mk, call "cb-install" [value ix h, Atom "cb-id", Atom "cb-pure-mk"]), (k, Atom "cb-return")]
             (comp ix c')
      Perform {}    -> let1 [(k, Atom "cb-id"), (mk, Atom "cb-pure-mk")] (comp ix c { isDirect = False })

caseOf :: Indices -> Value -> String -> SExpr -> String -> SExpr -> SExpr
caseOf ix v x1 e1 x2 e2 =
  let s = Atom "s"
  in  let1 [(s, value ix v)] $ List
        [ Atom "if", call "cb-inl?" [s]
        , let1 [(var x1, call "cb-inl-value" [s])] e1
        , let1 [(var x2, call "cb-inr-value" [s])] e2 ]

-- Each entry calls the other, so the body is compiled once.
function :: Indices -> SExpr -> String -> Comp -> SExpr
function ix self x c
  | isDirect c = procedure (lambda [var x] (direct ix c)) (lambda [var x, k, mk] (List [k, List [self, var x], mk]))
  | otherwise = procedure (lambda [var x] (List [self, var x, Atom "cb-id", Atom "cb-pure-mk"]))
                          (lambda [var x, k, mk] (comp ix c))
  where
    procedure (List [_, ps1, b1]) (List [_, ps2, b2]) =
      List [Atom "letrec", List [List [self, List [Atom "case-lambda", List [ps1, b1], List [ps2, b2]]]], self]
    procedure _ _ = error "function: not lambdas"

value :: Indices -> Value -> SExpr
value ix = \case
  Lit g       -> ground ix g
  Var x       -> var x
  Fun x c     -> function ix (Atom "self") x c
  Rec f x c   -> function ix (var f) x c
  Handler h   -> call "make-cb-handler"
    [ str (text h)
    , let (x, c) = retClause h in lambda [var x, k, mk] (comp ix c)
    , call "list" (map (clause ix) (opClauses h))
    , maybe (Atom "#f") (\(x, c) -> lambda [var x, k, mk] (comp ix c)) (finClause h) ]

-- Tail-resumptive clauses run at the operation: as an expression when their body is direct.
clause :: Indices -> OpClause -> SExpr
clause ix (OpClause o x r kind c) = call "vector" [Atom (show (ix Map.! o)), sym tag, proc]
  where
    (tag, proc) = case kind of
      TailResumptive
        | isDirect c -> ("pure", lambda [var x] (direct ix c))
        | otherwise  -> ("inplace", lambda [var x, k, mk] (comp ix c))
      _ -> ("general", lambda [var x, contVar, k, mk] (comp ix c))
    -- When both clause variables have the same name the argument shadows the continuation.
    contVar
      | x == r    = Atom "shadowed-k"
      | otherwise = var r

ground :: Indices -> Ground Value -> SExpr
ground ix = \case
  GInt i        -> Atom (show i)
  GDouble d     -> Atom (double d)
  GBool b       -> Atom (if b then "#t" else "#f")
  GString s     -> str s
  GUnit         -> Atom "cb-unit"
  GPair a b     -> call "make-cb-pair" [value ix a, value ix b]
  GEither L v   -> call "make-cb-inl" [value ix v]
  GEither R v   -> call "make-cb-inr" [value ix v]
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
  ++ [ render (call "cb-run" [ call "vector" (map str ops), lambda [k, mk] (comp ix c), str ty ]) ]
  where
    ops = Set.toList (operations c <> Set.fromList (map fst inbuiltOps))
    ix  = Map.fromList (zip ops [0 ..])
