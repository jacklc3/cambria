{-# LANGUAGE LambdaCase #-}

-- An effectful computation is translated under two Scheme variables: k, the pure continuation up to
-- the nearest handler, and mk, the elements of the continuation beyond it (see the prelude). A direct
-- computation is translated to an expression for its value.
module Compiler.CPS (program) where

import qualified Data.Map as Map
import qualified Data.Set as Set

import Syntax.Core (Ground(..), Ident, Op, Side(..))
import Primitives (aliases, inbuiltOps, primitives)
import Compiler.IR
import Compiler.Scheme
import Compiler.State (freeComp, freeValue)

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
      Do x c1 c2 | Just (h, v, c') <- appliedHandle x c1 c2 ->
        let1 [(mk, call "cb-install-from" [value ix h, value ix v, k, mk]), (k, Atom "cb-return")] (comp ix c')
      Do x c1 c2
        | isDirect c1 -> let1 [(var x, direct ix c1)] (comp ix c2)
        | otherwise   -> let1 [(k, lambda [var x, mk] (comp ix c2))] (comp ix c1)
      If v c1 c2    -> List [Atom "if", value ix v, comp ix c1, comp ix c2]
      Case v x1 c1 x2 c2 -> caseOf ix v x1 (comp ix c1) x2 (comp ix c2)
      App f v       -> List [value ix f, value ix v, k, mk]
      -- The handled computation starts a new segment; cb-return runs the return clause when it ends.
      Handle h c'   -> let1 [(mk, call "cb-install" [value ix h, k, mk]), (k, Atom "cb-return")] (comp ix c')

-- do x <- with h handle c in x v, where a native handler can start with the state v applied.
appliedHandle :: Ident -> Comp -> Comp -> Maybe (Value, Value, Comp)
appliedHandle x (Comp _ (Handle h c)) (Comp _ (App (Var g) v))
  | g == x, not (x `Set.member` freeValue v), maySupply h = Just (h, v, c)
  where
    maySupply = \case
      Handler hd -> case start <$> native hd of
        Just (Supplied _) -> True
        _                 -> False
      _ -> True
appliedHandle _ _ _ = Nothing

evidence :: Indices -> Op -> SExpr
evidence ix o = call "vector-ref" [call "cb-elem-ev" [call "car" [mk]], Atom (show (ix Map.! o))]

-- An effectful computation in a direct position runs to its value under the pure evidence.
direct :: Indices -> Comp -> SExpr
direct ix c@(Comp d s)
  | not d = let1 [(k, Atom "cb-id"), (mk, Atom "cb-pure-mk")] (comp ix c)
  | otherwise = case s of
      Return v      -> value ix v
      Do x c1 c2 | Just (h, v, c') <- appliedHandle x c1 c2 ->
        let1 [(mk, call "cb-install-from" [value ix h, value ix v, Atom "cb-id", Atom "cb-pure-mk"]), (k, Atom "cb-return")]
             (comp ix c')
      Do x c1 c2    -> let1 [(var x, direct ix c1)] (direct ix c2)
      If v c1 c2    -> List [Atom "if", value ix v, direct ix c1, direct ix c2]
      Case v x1 c1 x2 c2 -> caseOf ix v x1 (direct ix c1) x2 (direct ix c2)
      App f v       -> apply ix f v
      Handle h c'   ->
        let1 [(mk, call "cb-install" [value ix h, Atom "cb-id", Atom "cb-pure-mk"]), (k, Atom "cb-return")]
             (comp ix c')
      Perform {}    -> let1 [(k, Atom "cb-id"), (mk, Atom "cb-pure-mk")] (comp ix c { isDirect = False })

-- A primitive with an implementation in the prelude calls it, without building the argument pair.
apply :: Indices -> Value -> Value -> SExpr
apply ix f v = case f of
  Prim p | Just eq <- Map.lookup (Map.findWithDefault p p aliases) equalities
         , Lit (GPair a b) <- v
         , Just test <- literalTest a b ->
    eq (test [value ix a, value ix b])
  Prim p | Just (arity, impl) <- Map.lookup (Map.findWithDefault p p aliases) implementations ->
    case (arity, v) of
      (1, _)               -> call impl [value ix v]
      (_, Lit (GPair a b)) -> call impl [value ix a, value ix b]
      _ -> let s = Atom "s" in let1 [(s, value ix v)] (call impl [call "cb-pair-fst" [s], call "cb-pair-snd" [s]])
  _ -> List [value ix f, value ix v]

-- Equality with a literal of a type whose values cb-equal? compares by one Scheme predicate.
equalities :: Map.Map String (SExpr -> SExpr)
equalities = Map.fromList [("==", id), ("/=", \e -> call "not" [e])]

literalTest :: Value -> Value -> Maybe ([SExpr] -> SExpr)
literalTest a b = case (a, b) of
  (Lit g, _) -> test g
  (_, Lit g) -> test g
  _          -> Nothing
  where
    test = \case
      GInt _    -> Just (call "=")
      GBool _   -> Just (call "eq?")
      GString _ -> Just (call "string=?")
      _         -> Nothing

implementations :: Map.Map String (Int, String)
implementations = Map.fromList
  [ ("+", (2, "+")), ("-", (2, "-")), ("*", (2, "*")), ("max", (2, "max")), ("/", (2, "cb-divide"))
  , ("div", (2, "cb-div")), ("mod", (2, "cb-mod"))
  , ("++", (2, "string-append")), ("<", (2, "<")), (">", (2, ">")), ("<=", (2, "<=")), (">=", (2, ">="))
  , ("&&", (2, "cb-and")), ("||", (2, "cb-or")), ("==", (2, "cb-equal?")), ("/=", (2, "cb-not-equal?"))
  , ("hash", (1, "cb-hash-name")), ("fst", (1, "cb-pair-fst")), ("snd", (1, "cb-pair-snd"))
  , ("insert", (2, "cb-insert")), ("remove", (2, "cb-map-remove")), ("lookup", (2, "cb-lookup"))
  , ("member", (2, "cb-member")), ("winsert", (2, "cb-winsert")), ("wremove", (2, "cb-weak-remove"))
  , ("wlookup", (2, "cb-wlookup")), ("wmember", (2, "cb-wmember")), ("::", (2, "cb-cons"))
  , ("null", (1, "cb-null")), ("_uncons", (1, "cb-uncons")), ("absurd", (1, "cb-absurd"))
  , ("_matchfail", (1, "cb-matchfail")) ]

caseOf :: Indices -> Value -> String -> SExpr -> String -> SExpr -> SExpr
caseOf ix v x1 e1 x2 e2 =
  let s = Atom "s"
  in  let1 [(s, value ix v)] $ List
        [ Atom "if", call "cb-inl?" [s]
        , let1 [(var x1, call "cb-inl-value" [s])] e1
        , let1 [(var x2, call "cb-inr-value" [s])] e2 ]

-- The entry that does not hold the body calls the one that does.
function :: Indices -> SExpr -> String -> Comp -> SExpr
function ix self x c = List [Atom "letrec", List [List [self, List [Atom "case-lambda", directEntry, cpsEntry]]], self]
  where
    directEntry
      | isDirect c = List [List [var x], direct ix c]
      | otherwise  = List [List [var x], List [self, var x, Atom "cb-id", Atom "cb-pure-mk"]]
    cpsEntry
      | isDirect c = List [List [var x, k, mk], List [k, List [self, var x], mk]]
      | otherwise  = List [List [var x, k, mk], comp ix c]

value :: Indices -> Value -> SExpr
value ix = \case
  Lit g       -> ground ix g
  Var x       -> var x
  Prim x      -> var x
  Fun x c     -> function ix (Atom "self") x c
  Rec f x c   -> function ix (var f) x c
  Handler h   -> call "make-cb-handler"
    [ str (text h)
    , let (x, c) = retClause h in lambda [var x, k, mk] (comp ix c)
    , call "list" (map (clause ix) (opClauses h))
    , maybe (Atom "#f") (\(x, c) -> lambda [var x, k, mk] (comp ix c)) (finClause h)
    , maybe (Atom "#f") (nativeForm ix) (native h) ]

nativeForm :: Indices -> Native -> SExpr
nativeForm ix n = call "make-cb-native"
  [ let (x, s, c) = stateRet n in lambda [var x, var s, k, mk] (comp ix c)
  , call "list" (map (stateClause ix) (stateClauses n))
  , sym mode, from, after ]
  where
    none = Atom "#f"
    (mode, from, after) = case start n of
      Applied e rest -> ("applied", lambda [] (value ix e), maybe none (\(r, c) -> lambda [var r, k, mk] (comp ix c)) rest)
      Supplied Nothing -> ("supplied", none, none)
      Supplied (Just (s0, w, rest)) ->
        ( "supplied", lambda [var s0] (value ix w)
        , maybe none (\(r, c) -> lambda [var s0, var r, k, mk] (comp ix c)) rest )

-- A native clause takes the state after its argument. A tail-resumptive one returns the value it
-- resumes with and the new state, as two values when its body is direct, unless it keeps the state.
stateClause :: Indices -> StateClause -> SExpr
stateClause ix sc = call "vector" [Atom (show (ix Map.! stateOp sc)), sym tag, proc]
  where
    x = var (stateArg sc)
    s = var (stateVar sc)
    c = stateBody sc
    (tag, proc) = case stateResumption sc of
      TailResumptive
        | stateKept sc, isDirect c -> ("pure-kept", lambda [x] (direct ix c))
        | stateKept sc             -> ("inplace-kept", lambda [x, k, mk] (comp ix c))
      TailResumptive
        | isDirect c -> ("pure", lambda [x, s] (stateTails ix c))
        | otherwise  -> ("inplace", lambda [x, s, k, mk] (comp ix c))
      _ | Just e <- selective ix (stateOp sc) (Just (stateCont sc)) resume c ->
            ("select", lambda [x, s, k, mk, target] e)
      _ -> ("general", lambda [x, s, contVar, k, mk] (comp ix c))
    resume = \case
      Lit (GPair v w) -> List [Atom "begin", call "cb-sframe-state-set!" [target, value ix w], List [k, value ix v, mk]]
      p -> let1 [(Atom "p", value ix p)]
             (List [ Atom "begin", call "cb-sframe-state-set!" [target, call "cb-pair-snd" [Atom "p"]]
                   , List [k, call "cb-pair-fst" [Atom "p"], mk] ])
    contVar
      | stateArg sc == stateCont sc = Atom "shadowed-k"
      | otherwise                   = var (stateCont sc)

-- Each path of a direct tail-resumptive body ends in a return of a pair of the value and the state.
stateTails :: Indices -> Comp -> SExpr
stateTails ix c@(Comp _ s) = case s of
  Return (Lit (GPair v w)) -> call "values" [value ix v, value ix w]
  Do x c1 c2         -> let1 [(var x, direct ix c1)] (stateTails ix c2)
  If v c1 c2         -> List [Atom "if", value ix v, stateTails ix c1, stateTails ix c2]
  Case v x1 c1 x2 c2 -> caseOf ix v x1 (stateTails ix c1) x2 (stateTails ix c2)
  _ -> let p = Atom "p" in let1 [(p, direct ix c)] (call "values" [call "cb-pair-fst" [p], call "cb-pair-snd" [p]])

-- Tail-resumptive clauses run at the operation: as an expression when their body is direct.
clause :: Indices -> OpClause -> SExpr
clause ix (OpClause o x r kind c) = call "vector" [Atom (show (ix Map.! o)), sym tag, proc]
  where
    (tag, proc) = case kind of
      TailResumptive
        | isDirect c -> ("pure", lambda [var x] (direct ix c))
        | otherwise  -> ("inplace", lambda [var x, k, mk] (comp ix c))
      _ | Just e <- selective ix o (if x == r then Nothing else Just r) (\v -> List [k, value ix v, mk]) c ->
            ("select", lambda [var x, k, mk, target] e)
      _ -> ("general", lambda [var x, contVar, k, mk] (comp ix c))
    -- When both clause variables have the same name the argument shadows the continuation.
    contVar
      | x == r    = Atom "shadowed-k"
      | otherwise = var r

target :: SExpr
target = Atom "target"

-- A clause that decides by direct computations, which perform nothing and so capture nothing, between
-- tail calls of its continuation r and leaves where r does not occur. It runs at the operation: a tail
-- call continues the operation's continuation, and any other leaf first discards the elements up to
-- the handler's frame (target), as the capture it never resumes would, and runs outside the frame.
selective :: Indices -> Op -> Maybe Ident -> (Value -> SExpr) -> Comp -> Maybe SExpr
selective ix o r resume = go
  where
    absent fv = maybe True (`Set.notMember` fv) r
    go c@(Comp _ s)
      | absent (freeComp c) =
          Just (List [ Atom "let-values", List [List [List [k, mk], call "cb-escape" [target, Atom (show (ix Map.! o)), mk]]]
                     , comp ix c ])
      | otherwise = case s of
          App (Var f) v | Just f == r, absent (freeValue v) -> Just (resume v)
          Do x c1 c2 | isDirect c1, Just x /= r, absent (freeComp c1) -> let1 [(var x, direct ix c1)] <$> go c2
          If v c1 c2 | absent (freeValue v) -> (\e1 e2 -> List [Atom "if", value ix v, e1, e2]) <$> go c1 <*> go c2
          Case v x1 c1 x2 c2 | absent (freeValue v), Just x1 /= r, Just x2 /= r ->
            (\e1 e2 -> caseOf ix v x1 e1 x2 e2) <$> go c1 <*> go c2
          _ -> Nothing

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
