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
import Compiler.Flatten (Parts(..), components, flatten)
import Compiler.State (freeComp, freeValue)

-- ix: the index of each operation in the evidence vectors. workers: the functions in scope that have a
-- worker taking their argument's components (see Compiler.Flatten), with the worker's Scheme name.
data Env = Env
  { ix      :: Map.Map Op Int
  , workers :: Map.Map Ident (SExpr, Parts)
  }

k, mk :: SExpr
k  = Atom "k"
mk = Atom "mk"

comp :: Env -> Comp -> SExpr
comp env c@(Comp d s)
  | d = List [k, direct env c, mk]
  | otherwise = case s of
      Return v      -> List [k, value env v, mk]
      Perform o v   -> List [evidence env o, value env v, k, mk]
      Do x c1 c2 | Just (h, v, c') <- appliedHandle x c1 c2 ->
        let1 [(mk, call "cb-install-from" [value env h, value env v, k, mk]), (k, Atom "cb-return")] (comp env c')
      Do x (Comp _ (Return fn)) c2 | Just def <- define env (Just x) fn -> bound env x def (\env' -> comp env' c2)
      Do x c1 c2
        | isDirect c1 -> let1 [(var x, direct env c1)] (comp env c2)
        | otherwise   -> let1 [(k, lambda [var x, mk] (comp env c2))] (comp env c1)
      If v c1 c2    -> List [Atom "if", value env v, comp env c1, comp env c2]
      Case v x1 c1 x2 c2 -> caseOf env v x1 (comp env c1) x2 (comp env c2)
      CasePair v x1 x2 c' -> pairOf env v x1 x2 (comp env c')
      App f v       -> call' env f v [k, mk]
      -- The handled computation starts a new segment; cb-return runs the return clause when it ends.
      Handle h c'   -> let1 [(mk, call "cb-install" [value env h, k, mk]), (k, Atom "cb-return")] (comp env c')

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

evidence :: Env -> Op -> SExpr
evidence env o = call "vector-ref" [call "cb-elem-ev" [call "car" [mk]], Atom (show (ix env Map.! o))]

-- An effectful computation in a direct position runs to its value under the pure evidence.
direct :: Env -> Comp -> SExpr
direct env c@(Comp d s)
  | not d = let1 [(k, Atom "cb-id"), (mk, Atom "cb-pure-mk")] (comp env c)
  | otherwise = case s of
      Return v      -> value env v
      Do x c1 c2 | Just (h, v, c') <- appliedHandle x c1 c2 ->
        let1 [(mk, call "cb-install-from" [value env h, value env v, Atom "cb-id", Atom "cb-pure-mk"]), (k, Atom "cb-return")]
             (comp env c')
      Do x (Comp _ (Return fn)) c2 | Just def <- define env (Just x) fn -> bound env x def (\env' -> direct env' c2)
      Do x c1 c2    -> let1 [(var x, direct env c1)] (direct env c2)
      If v c1 c2    -> List [Atom "if", value env v, direct env c1, direct env c2]
      Case v x1 c1 x2 c2 -> caseOf env v x1 (direct env c1) x2 (direct env c2)
      CasePair v x1 x2 c' -> pairOf env v x1 x2 (direct env c')
      App f v       -> apply env f v
      Handle h c'   ->
        let1 [(mk, call "cb-install" [value env h, Atom "cb-id", Atom "cb-pure-mk"]), (k, Atom "cb-return")]
             (comp env c')
      Perform {}    -> let1 [(k, Atom "cb-id"), (mk, Atom "cb-pure-mk")] (comp env c { isDirect = False })

-- A primitive with an implementation in the prelude calls it, without building the argument pair.
apply :: Env -> Value -> Value -> SExpr
apply env f v = case f of
  Prim p | Just eq <- Map.lookup (Map.findWithDefault p p aliases) equalities
         , Lit (GPair a b) <- v
         , Just test <- literalTest a b ->
    eq (test [value env a, value env b])
  Prim p | Just (arity, impl) <- Map.lookup (Map.findWithDefault p p aliases) implementations ->
    case (arity, v) of
      (1, _)               -> call impl [value env v]
      (_, Lit (GPair a b)) -> call impl [value env a, value env b]
      _ -> let s = Atom "s" in let1 [(s, value env v)] (call impl [call "cb-pair-fst" [s], call "cb-pair-snd" [s]])
  _ -> call' env f v []

-- A call of a function with a worker, on an argument whose components are at hand, calls the worker.
call' :: Env -> Value -> Value -> [SExpr] -> SExpr
call' env f v rest = case f of
  Var g | Just (w, parts) <- Map.lookup g (workers env), Just args <- components parts v ->
    List (w : map (argument env) args ++ rest)
  Rec {} | Just def <- define env Nothing f, Just args <- components (defParts def) v ->
    List [Atom "letrec", defBindings def, List (defWorker def : map (argument env) args ++ rest)]
  _ -> List (value env f : value env v : rest)

argument :: Env -> Either Value (Value, [Side]) -> SExpr
argument env = \case
  Left v          -> value env v
  Right (v, path) -> foldl (\e d -> call (if d == L then "cb-pair-fst" else "cb-pair-snd") [e]) (value env v) path

-- A function whose parameter is split: the letrec bindings of its worker and of the function itself,
-- named name, which passes its argument's components to the worker.
data Definition = Definition
  { defBindings :: SExpr
  , defName     :: Ident
  , defWorker   :: SExpr
  , defParts    :: Parts
  }

-- A recursive function, or a function bound to the name x.
define :: Env -> Maybe Ident -> Value -> Maybe Definition
define env x fn = case fn of
  Rec f p c -> make f True p c
  Fun p c | Just g <- x -> make g False p c
  _ -> Nothing
  where
    make name recursive p c = do
      (ps, split, c') <- flatten p c
      let w = var (name ++ "%worker")
          env' | recursive = env { workers = Map.insert name (w, split) (workers env) }
               | otherwise = env
          arg = Atom "p"
          wrapper = List
            [ Atom "case-lambda"
            , List [List [arg], List (w : projections split arg)]
            , List [List [arg, k, mk], List (w : projections split arg ++ [k, mk])] ]
      return (Definition (List [List [w, entries env' w (map var ps) c'], List [var name, wrapper]]) name w split)
    projections split e = case split of
      Whole     -> [e]
      Split a b -> projections a (call "cb-pair-fst" [e]) ++ projections b (call "cb-pair-snd" [e])

-- do x <- return fn in rest, where fn has a worker: rest calls the worker where it calls x.
bound :: Env -> Ident -> Definition -> (Env -> SExpr) -> SExpr
bound env x def rest = List [Atom "letrec", defBindings def, alias (rest env')]
  where
    env' = env { workers = Map.insert x (defWorker def, defParts def) (workers env) }
    alias body
      | defName def == x = body
      | otherwise        = let1 [(var x, var (defName def))] body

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

caseOf :: Env -> Value -> String -> SExpr -> String -> SExpr -> SExpr
caseOf env v x1 e1 x2 e2 =
  let s = Atom "s"
  in  let1 [(s, value env v)] $ List
        [ Atom "if", call "cb-inl?" [s]
        , let1 [(var x1, call "cb-inl-value" [s])] e1
        , let1 [(var x2, call "cb-inr-value" [s])] e2 ]

pairOf :: Env -> Value -> String -> String -> SExpr -> SExpr
pairOf env v x1 x2 e =
  let s = Atom "s"
  in  let1 [(s, value env v)] $
        let1 [(var x1, call "cb-pair-fst" [s])] (let1 [(var x2, call "cb-pair-snd" [s])] e)

function :: Env -> SExpr -> String -> Comp -> SExpr
function env self x c = List [Atom "letrec", List [List [self, entries env self [var x] c]], self]

-- The direct and CPS entries of a function named self; the entry that does not hold the body calls the
-- one that does.
entries :: Env -> SExpr -> [SExpr] -> Comp -> SExpr
entries env self params c = List [Atom "case-lambda", directEntry, cpsEntry]
  where
    directEntry
      | isDirect c = List [List params, direct env c]
      | otherwise  = List [List params, List (self : params ++ [Atom "cb-id", Atom "cb-pure-mk"])]
    cpsEntry
      | isDirect c = List [List (params ++ [k, mk]), List [k, List (self : params), mk]]
      | otherwise  = List [List (params ++ [k, mk]), comp env c]

value :: Env -> Value -> SExpr
value env = \case
  Lit g       -> ground env g
  Var x       -> var x
  Prim x      -> var x
  Fun x c     -> function env (Atom "self") x c
  fn@(Rec f x c)
    | Just def <- define env Nothing fn -> List [Atom "letrec", defBindings def, var (defName def)]
    | otherwise -> function env (var f) x c
  Handler h   -> call "make-cb-handler"
    [ str (text h)
    , let (x, c) = retClause h in lambda [var x, k, mk] (comp env c)
    , call "list" (map (clause env) (opClauses h))
    , maybe (Atom "#f") (\(x, c) -> lambda [var x, k, mk] (comp env c)) (finClause h)
    , maybe (Atom "#f") (nativeForm env) (native h) ]

nativeForm :: Env -> Native -> SExpr
nativeForm env n = call "make-cb-native"
  [ let (x, s, c) = stateRet n in lambda [var x, var s, k, mk] (comp env c)
  , call "list" (map (stateClause env) (stateClauses n))
  , sym mode, from, after ]
  where
    none = Atom "#f"
    (mode, from, after) = case start n of
      Applied e rest -> ("applied", lambda [] (value env e), maybe none (\(r, c) -> lambda [var r, k, mk] (comp env c)) rest)
      Supplied Nothing -> ("supplied", none, none)
      Supplied (Just (s0, w, rest)) ->
        ( "supplied", lambda [var s0] (value env w)
        , maybe none (\(r, c) -> lambda [var s0, var r, k, mk] (comp env c)) rest )

-- A native clause takes the state after its argument. A tail-resumptive one returns the value it
-- resumes with and the new state, as two values when its body is direct, unless it keeps the state.
stateClause :: Env -> StateClause -> SExpr
stateClause env sc = call "vector" [Atom (show (ix env Map.! stateOp sc)), sym tag, proc]
  where
    x = var (stateArg sc)
    s = var (stateVar sc)
    c = stateBody sc
    (tag, proc) = case stateResumption sc of
      TailResumptive
        | stateKept sc, isDirect c -> ("pure-kept", lambda [x] (direct env c))
        | stateKept sc             -> ("inplace-kept", lambda [x, k, mk] (comp env c))
      TailResumptive
        | isDirect c -> ("pure", lambda [x, s] (stateTails env c))
        | otherwise  -> ("inplace", lambda [x, s, k, mk] (comp env c))
      _ | Just e <- selective env (stateOp sc) (Just (stateCont sc)) resume c ->
            ("select", lambda [x, s, k, mk, target] e)
      _ -> ("general", lambda [x, s, contVar, k, mk] (comp env c))
    resume = \case
      Lit (GPair v w) -> List [Atom "begin", call "cb-sframe-state-set!" [target, value env w], List [k, value env v, mk]]
      p -> let1 [(Atom "p", value env p)]
             (List [ Atom "begin", call "cb-sframe-state-set!" [target, call "cb-pair-snd" [Atom "p"]]
                   , List [k, call "cb-pair-fst" [Atom "p"], mk] ])
    contVar
      | stateArg sc == stateCont sc = Atom "shadowed-k"
      | otherwise                   = var (stateCont sc)

-- Each path of a direct tail-resumptive body ends in a return of a pair of the value and the state.
stateTails :: Env -> Comp -> SExpr
stateTails env c@(Comp _ s) = case s of
  Return (Lit (GPair v w)) -> call "values" [value env v, value env w]
  Do x c1 c2         -> let1 [(var x, direct env c1)] (stateTails env c2)
  If v c1 c2         -> List [Atom "if", value env v, stateTails env c1, stateTails env c2]
  Case v x1 c1 x2 c2 -> caseOf env v x1 (stateTails env c1) x2 (stateTails env c2)
  CasePair v x1 x2 c' -> pairOf env v x1 x2 (stateTails env c')
  _ -> let p = Atom "p" in let1 [(p, direct env c)] (call "values" [call "cb-pair-fst" [p], call "cb-pair-snd" [p]])

-- Tail-resumptive clauses run at the operation: as an expression when their body is direct.
clause :: Env -> OpClause -> SExpr
clause env (OpClause o x r kind c) = call "vector" [Atom (show (ix env Map.! o)), sym tag, proc]
  where
    (tag, proc) = case kind of
      TailResumptive
        | isDirect c -> ("pure", lambda [var x] (direct env c))
        | otherwise  -> ("inplace", lambda [var x, k, mk] (comp env c))
      _ | Just e <- selective env o (if x == r then Nothing else Just r) (\v -> List [k, value env v, mk]) c ->
            ("select", lambda [var x, k, mk, target] e)
      _ -> ("general", lambda [var x, contVar, k, mk] (comp env c))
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
selective :: Env -> Op -> Maybe Ident -> (Value -> SExpr) -> Comp -> Maybe SExpr
selective env o r resume = go
  where
    absent fv = maybe True (`Set.notMember` fv) r
    go c@(Comp _ s)
      | absent (freeComp c) =
          Just (List [ Atom "let-values", List [List [List [k, mk], call "cb-escape" [target, Atom (show (ix env Map.! o)), mk]]]
                     , comp env c ])
      | otherwise = case s of
          App (Var f) v | Just f == r, absent (freeValue v) -> Just (resume v)
          Do x c1 c2 | isDirect c1, Just x /= r, absent (freeComp c1) -> let1 [(var x, direct env c1)] <$> go c2
          If v c1 c2 | absent (freeValue v) -> (\e1 e2 -> List [Atom "if", value env v, e1, e2]) <$> go c1 <*> go c2
          Case v x1 c1 x2 c2 | absent (freeValue v), Just x1 /= r, Just x2 /= r ->
            (\e1 e2 -> caseOf env v x1 e1 x2 e2) <$> go c1 <*> go c2
          CasePair v x1 x2 c' | absent (freeValue v), Just x1 /= r, Just x2 /= r ->
            pairOf env v x1 x2 <$> go c'
          _ -> Nothing

ground :: Env -> Ground Value -> SExpr
ground env = \case
  GInt i        -> Atom (show i)
  GDouble d     -> Atom (double d)
  GBool b       -> Atom (if b then "#t" else "#f")
  GString s     -> str s
  GUnit         -> Atom "cb-unit"
  GPair a b     -> call "make-cb-pair" [value env a, value env b]
  GEither L v   -> call "make-cb-inl" [value env v]
  GEither R v   -> call "make-cb-inr" [value env v]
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
  ++ [ render (call "cb-run" [ call "vector" (map str ops), lambda [k, mk] (comp env c), str ty ]) ]
  where
    ops = Set.toList (operations c <> Set.fromList (map fst inbuiltOps))
    env  = Env (Map.fromList (zip ops [0 ..])) Map.empty
