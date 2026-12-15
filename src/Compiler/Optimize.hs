{-# LANGUAGE LambdaCase #-}

-- Rewrites the IR before the CPS translation. Every binder is renamed apart first, so no rewrite has
-- to avoid capture: a computation keeps its meaning wherever it moves inside its free variables' scope.
module Compiler.Optimize (optimize) where

import Control.Monad ((>=>))
import Control.Monad.State (State, evalState, state)
import qualified Data.Map as Map
import qualified Data.Set as Set

import Syntax.Core (Ground(..), Ident, Op, Side(..))
import Compiler.IR

-- budget: how many more IR nodes specialization may copy.
data Supply = Supply { next :: Int, budget :: Int }

type Fresh = State Supply

optimize :: Comp -> Comp
optimize c = evalState (pipeline c) (Supply 0 (2000 + 4 * size c))
  where
    pipeline = rename Map.empty >=> cleanup >=> resolve >=> cleanup >=> resolve >=> cleanup >=> cleanup
    cleanup = direct . simplify

fresh :: Ident -> Fresh Ident
fresh x = (\n -> takeWhile (/= '#') x ++ "#" ++ show n) <$> tick

tick :: Fresh Int
tick = state (\s -> (next s, s { next = next s + 1 }))

spend :: Int -> Fresh Bool
spend n = state (\s -> if n <= budget s then (True, s { budget = budget s - n }) else (False, s))

size :: Comp -> Int
size (Comp _ s) = 1 + case s of
  Return v         -> valueSize v
  Perform _ v      -> valueSize v
  Do _ c1 c2       -> size c1 + size c2
  If v c1 c2       -> valueSize v + size c1 + size c2
  Case v _ c1 _ c2 -> valueSize v + size c1 + size c2
  CasePair v _ _ c -> valueSize v + size c
  App f v          -> valueSize f + valueSize v
  Handle h c       -> valueSize h + size c
  where
    valueSize = \case
      Lit g     -> 1 + sum (fmap valueSize g)
      Fun _ c   -> size c
      Rec _ _ c -> size c
      Handler h -> size (snd (retClause h)) + sum (map (size . body) (opClauses h))
                   + maybe 0 (size . snd) (finClause h)
      _         -> 1

-- Gives every binder a fresh name; env maps the variables in scope to their new names.
rename :: Map.Map Ident Ident -> Comp -> Fresh Comp
rename env (Comp d s) = Comp d <$> case s of
  Return v      -> Return <$> renameValue env v
  Perform o v   -> Perform o <$> renameValue env v
  Do x c1 c2    -> do
    c1' <- rename env c1
    (x', env') <- binder x env
    Do x' c1' <$> rename env' c2
  If v c1 c2    -> If <$> renameValue env v <*> rename env c1 <*> rename env c2
  Case v x1 c1 x2 c2 -> do
    v' <- renameValue env v
    (x1', env1) <- binder x1 env
    (x2', env2) <- binder x2 env
    Case v' x1' <$> rename env1 c1 <*> pure x2' <*> rename env2 c2
  CasePair v x1 x2 c -> do
    v' <- renameValue env v
    (x1', env1) <- binder x1 env
    (x2', env2) <- binder x2 env1
    CasePair v' x1' x2' <$> rename env2 c
  App f v       -> App <$> renameValue env f <*> renameValue env v
  Handle h c    -> Handle <$> renameValue env h <*> rename env c

binder :: Ident -> Map.Map Ident Ident -> Fresh (Ident, Map.Map Ident Ident)
binder x env = do
  x' <- fresh x
  return (x', Map.insert x x' env)

renameValue :: Map.Map Ident Ident -> Value -> Fresh Value
renameValue env = \case
  Lit g     -> Lit <$> traverse (renameValue env) g
  Var x     -> return (Var (Map.findWithDefault x x env))
  Prim p    -> return (Prim p)
  Fun x c   -> do
    (x', env') <- binder x env
    Fun x' <$> rename env' c
  Rec f x c -> do
    (f', env1) <- binder f env
    (x', env2) <- binder x env1
    Rec f' x' <$> rename env2 c
  Handler h -> do
    let (xr, cr) = retClause h
    (xr', envr) <- binder xr env
    cr' <- rename envr cr
    ocs <- mapM clause (opClauses h)
    fin <- traverse (\(xf, cf) -> do
             (xf', envf) <- binder xf env
             (,) xf' <$> rename envf cf) (finClause h)
    return (Handler h { retClause = (xr', cr'), opClauses = ocs, finClause = fin })
  where
    -- The argument is bound after the continuation, so it shadows it when they share a name.
    clause oc = do
      (r', env1) <- binder (cont oc) env
      (x', env2) <- binder (arg oc) env1
      b <- rename env2 (body oc)
      return oc { arg = x', cont = r', body = b }

-- Occurrences of each variable. One under a function or handler counts twice unless it is the
-- function of a call, so that only a function value moves into one, where the call then reduces.
data Occurrences = Occurrences
  { uses        :: Map.Map Ident Int
  , underLambda :: Set.Set Ident
  }

occurrences :: Comp -> Occurrences
occurrences c0 = Occurrences (Map.fromListWith (+) [ (x, n) | (x, n, _) <- occs ])
                             (Set.fromList [ x | (x, _, True) <- occs ])
  where
    occs = comp False c0 []
    comp lam (Comp _ s) = case s of
      Return v           -> value lam v
      Perform _ v        -> value lam v
      Do _ c1 c2         -> comp lam c1 . comp lam c2
      If v c1 c2         -> value lam v . comp lam c1 . comp lam c2
      Case v _ c1 _ c2   -> value lam v . comp lam c1 . comp lam c2
      CasePair v _ _ c   -> value lam v . comp lam c
      App (Var f) v      -> ((f, 1, lam) :) . value lam v
      App f v            -> value lam f . value lam v
      Handle h c         -> value lam h . comp lam c
    value lam = \case
      Lit g     -> foldr ((.) . value lam) id g
      Var x     -> ((x, if lam then 2 else 1, lam) :)
      Prim _    -> id
      Fun _ c   -> comp True c
      Rec _ _ c -> comp True c
      Handler h -> comp True (snd (retClause h))
                   . foldr ((.) . comp True . body) id (opClauses h)
                   . maybe id (comp True . snd) (finClause h)

atomic :: Value -> Bool
atomic = \case
  Var _ -> True
  Prim _ -> True
  Lit g -> case g of
    GPair _ _   -> False
    GEither _ _ -> False
    _           -> True
  _ -> False

-- Substitutes values bound by return when that duplicates no work, reduces calls of function values,
-- branches on known values and projections of known pairs, and reassociates sequencing. Each round
-- counts occurrences afresh; a stale count only ever blocks a substitution.
simplify :: Comp -> Comp
simplify c = iterate (\c' -> simplifyWith (occurrences c') Map.empty c') c !! 3

simplifyWith :: Occurrences -> Map.Map Ident Value -> Comp -> Comp
simplifyWith occ = comp
  where
    comp sub (Comp d s) = case s of
      Return v    -> Comp d (Return (value sub v))
      Perform o v -> Comp d (Perform o (value sub v))
      Do x c1 c2  ->
        let c1' = comp sub c1
        in  case shape c1' of
              Return v | substitutable x v -> comp (Map.insert x v sub) c2
              Do y a b -> Comp d (Do y a (Comp (d || isDirect b && isDirect c2) (Do x b (comp sub c2))))
              CasePair v y1 y2 b -> Comp d (CasePair v y1 y2 (Comp (d || isDirect b && isDirect c2) (Do x b (comp sub c2))))
              _ -> case comp sub c2 of
                Comp _ (Return (Var y)) | y == x -> c1'
                c2' -> Comp d (Do x c1' c2')
      If v c1 c2 -> case value sub v of
        Lit (GBool b) -> comp sub (if b then c1 else c2)
        v'            -> Comp d (If v' (comp sub c1) (comp sub c2))
      Case v x1 c1 x2 c2 -> case value sub v of
        Lit (GEither L w) -> Comp d (Do x1 (Comp True (Return w)) (comp sub c1))
        Lit (GEither R w) -> Comp d (Do x2 (Comp True (Return w)) (comp sub c2))
        v'                -> Comp d (Case v' x1 (comp sub c1) x2 (comp sub c2))
      CasePair v x1 x2 c' -> case value sub v of
        Lit (GPair a b) -> Comp d (Do x1 (Comp True (Return a)) (Comp d (Do x2 (Comp True (Return b)) (comp sub c'))))
        v'              -> Comp d (CasePair v' x1 x2 (comp sub c'))
      App f v -> case (value sub f, value sub v) of
        (Fun x c', v')                  -> Comp d (Do x (Comp True (Return v')) c')
        (Prim "fst", Lit (GPair a _))   -> Comp d (Return a)
        (Prim "snd", Lit (GPair _ b))   -> Comp d (Return b)
        (f', v')                        -> Comp d (App f' v')
      Handle h c' -> Comp d (Handle (value sub h) (comp sub c'))

    value sub = \case
      Lit g     -> Lit (fmap (value sub) g)
      Var x     -> Map.findWithDefault (Var x) x sub
      Prim p    -> Prim p
      Fun x c   -> Fun x (comp sub c)
      Rec f x c -> Rec f x (comp sub c)
      Handler h -> Handler h
        { retClause = fmap (comp sub) (retClause h)
        , opClauses = [ oc { body = comp sub (body oc) } | oc <- opClauses h ]
        , finClause = fmap (fmap (comp sub)) (finClause h)
        }

    -- A recursive function keeps its name, by which calls of it are specialized.
    substitutable x v = case (Map.findWithDefault 0 x (uses occ), v) of
      (0, _)       -> True
      (_, Rec {})  -> False
      (1, Fun {})  -> True
      (1, _)       -> atomic v || not (x `Set.member` underLambda occ)
      _            -> atomic v

-- The functions bound by name: let-bound function values and recursive functions' own names.
functions :: Comp -> Map.Map Ident Comp
functions = comp
  where
    comp (Comp _ s) = case s of
      Return v          -> value v
      Perform _ v       -> value v
      Do x c1 c2        -> named x c1 <> comp c1 <> comp c2
      If v c1 c2        -> value v <> comp c1 <> comp c2
      Case v _ c1 _ c2  -> value v <> comp c1 <> comp c2
      CasePair v _ _ c  -> value v <> comp c
      App f v           -> value f <> value v
      Handle h c        -> value h <> comp c
    named x = \case
      Comp _ (Return (Fun _ b))   -> Map.singleton x b
      Comp _ (Return (Rec _ _ b)) -> Map.singleton x b
      _                           -> mempty
    value = \case
      Lit g     -> foldMap value g
      Fun _ c   -> comp c
      Rec f _ c -> Map.insert f c (comp c)
      Handler h -> comp (snd (retClause h)) <> foldMap (comp . body) (opClauses h)
                   <> foldMap (comp . snd) (finClause h)
      _         -> mempty

-- Marks as direct every computation that performs nothing, given the functions whose bodies perform
-- nothing, and removes a handle of a known handler whose handled computation performs nothing: it is
-- the return clause, then the finally clause. The functions are the greatest set whose bodies are
-- direct assuming them.
direct :: Comp -> Fresh Comp
direct c0 = rewrite c0
  where
    defs = functions c0
    handlers = handlerValues c0
    known = fixpoint (Map.keysSet defs)
    fixpoint s =
      let s' = Set.filter (\f -> directIn s (defs Map.! f)) s
      in  if s' == s then s else fixpoint s'

    knownHandler = \case
      Handler h -> Just (return h)
      Var x     -> copy <$> Map.lookup x handlers
      _         -> Nothing
    -- A handler bound by name may be removed at several handles, so each gets its own binders.
    copy h = do
      (xr, envr) <- binder (fst (retClause h)) Map.empty
      cr <- rename envr (snd (retClause h))
      fin <- traverse (\(xf, cf) -> do
               (xf', envf) <- binder xf Map.empty
               (,) xf' <$> rename envf cf) (finClause h)
      return h { retClause = (xr, cr), finClause = fin }

    rewrite (Comp d s) = case s of
      Handle hv b | Just h <- knownHandler hv -> do
        b' <- rewrite b
        if isDirect b' then h >>= inline d b' else return (Comp d (Handle hv b'))
      _ -> do
        s' <- shapeWith s
        return (Comp (d || syntactic s') s')

    shapeWith = \case
      Return v           -> Return <$> value v
      Perform o v        -> Perform o <$> value v
      Do x c1 c2         -> Do x <$> rewrite c1 <*> rewrite c2
      If v c1 c2         -> If <$> value v <*> rewrite c1 <*> rewrite c2
      Case v x1 c1 x2 c2 -> Case <$> value v <*> pure x1 <*> rewrite c1 <*> pure x2 <*> rewrite c2
      CasePair v x1 x2 c -> CasePair <$> value v <*> pure x1 <*> pure x2 <*> rewrite c
      App f v            -> App <$> value f <*> value v
      Handle h c         -> Handle <$> value h <*> rewrite c

    inline d b h = do
      let (xr, cr) = retClause h
      cr' <- rewrite cr
      let ret = Comp (isDirect cr') (Do xr b cr')
      case finClause h of
        Nothing       -> return ret { isDirect = d || isDirect ret }
        Just (xf, cf) -> do
          cf' <- rewrite cf
          return (Comp (d || isDirect ret && isDirect cf') (Do xf ret cf'))

    value = \case
      Lit g     -> Lit <$> traverse value g
      Fun x c   -> Fun x <$> rewrite c
      Rec f x c -> Rec f x <$> rewrite c
      Handler h -> do
        ret <- traverse rewrite (retClause h)
        ocs <- mapM (\oc -> (\b -> oc { body = b }) <$> rewrite (body oc)) (opClauses h)
        fin <- traverse (traverse rewrite) (finClause h)
        return (Handler h { retClause = ret, opClauses = ocs, finClause = fin })
      v         -> return v

    syntactic = shapeDirect known isDirect

    directIn s (Comp d sh) = d || case sh of
      Handle hv b | Just h <- knownValue hv ->
        directIn s b && directIn s (snd (retClause h)) && all (directIn s . snd) (finClause h)
      _ -> shapeDirect s (directIn s) sh
    knownValue = \case
      Handler h -> Just h
      Var x     -> Map.lookup x handlers
      _         -> Nothing

-- The handler values bound by name.
handlerValues :: Comp -> Map.Map Ident Handler
handlerValues (Comp _ s) = case s of
  Return v         -> value v
  Perform _ v      -> value v
  Do x c1 c2       -> named x c1 <> handlerValues c1 <> handlerValues c2
  If v c1 c2       -> value v <> handlerValues c1 <> handlerValues c2
  Case v _ c1 _ c2 -> value v <> handlerValues c1 <> handlerValues c2
  CasePair v _ _ c -> value v <> handlerValues c
  App f v          -> value f <> value v
  Handle h c       -> value h <> handlerValues c
  where
    named x = \case
      Comp _ (Return (Handler h)) -> Map.singleton x h
      _                           -> mempty
    value = \case
      Lit g     -> foldMap value g
      Fun _ c   -> handlerValues c
      Rec _ _ c -> handlerValues c
      Handler h -> handlerValues (snd (retClause h)) <> foldMap (handlerValues . body) (opClauses h)
                   <> foldMap (handlerValues . snd) (finClause h)
      _         -> mempty

shapeDirect :: Set.Set Ident -> (Comp -> Bool) -> Shape -> Bool
shapeDirect fs dir = \case
  Return _         -> True
  Perform _ _      -> False
  Do _ c1 c2       -> dir c1 && dir c2
  If _ c1 c2       -> dir c1 && dir c2
  Case _ _ c1 _ c2 -> dir c1 && dir c2
  CasePair _ _ _ c -> dir c
  App (Prim _) _   -> True
  App (Var f) _    -> f `Set.member` fs
  App (Rec f _ _) _ -> f `Set.member` fs
  App _ _          -> False
  Handle _ _       -> False

-- known: for each operation whose innermost handler is statically known and has a clause that can run
-- at the operation, that handler's number and clause. handlers and named: let-bound handler and
-- function values. specialized: the copies of functions in scope, by function and the handlers they
-- assume. depth: how many copies of each function enclose this point.
data Env = Env
  { known       :: Map.Map Op (Int, OpClause)
  , handlers    :: Map.Map Ident Handler
  , named       :: Map.Map Ident Function
  , specialized :: Map.Map (Int, [(Op, Int)]) Ident
  , depth       :: Map.Map Int Int
  }

-- ops: the operations the body performs outside function values, directly or by calling a named function.
data Function = Function
  { number :: Int
  , param  :: Ident
  , self   :: Maybe Ident
  , code   :: Comp
  , ops    :: Set.Set Op
  }

-- Replaces each operation whose handler is statically known by the handler's clause, when the clause
-- is tail-resumptive and performs nothing, so it computes the value the operation resumes with.
-- An operation's handler is known where it is performed in the handled computation of a handle of a
-- known handler value, outside any function or handler value, which may run under other handlers.
-- Each handle in between must not handle it, and must resume its continuations in place (see
-- resumesInPlace): a continuation captured by it holds the frames up to it only, which could otherwise
-- be resumed under another handler for the operation.
--
-- A call of a named function where the handlers of some operations it performs are known is replaced
-- by a call of a copy of the function resolved against them, since its body runs where it is called.
-- A recursive function's copy calls itself where the original would, under the same handlers.
resolve :: Comp -> Fresh Comp
resolve = comp (Env mempty mempty mempty mempty mempty)
  where
    comp env (Comp d s) = Comp d <$> case s of
      Return v -> Return <$> value env v
      Perform o v -> case Map.lookup o (known env) of
        Just (_, oc) -> do
          x' <- fresh (arg oc)
          b  <- rename (Map.singleton (arg oc) x') (body oc)
          v' <- value env v
          return (Do x' (Comp True (Return v')) b)
        Nothing -> Perform o <$> value env v
      Do x c1 c2 -> do
        c1' <- comp env c1
        env' <- case shape c1' of
          Return (Handler h) -> return env { handlers = Map.insert x h (handlers env) }
          Return (Fun p b)   -> define x p Nothing b env
          Return (Rec r p b) -> define x p (Just r) b env
          _                  -> return env
        Do x c1' <$> comp env' c2
      If v c1 c2 -> If <$> value env v <*> comp env c1 <*> comp env c2
      Case v x1 c1 x2 c2 -> Case <$> value env v <*> pure x1 <*> comp env c1 <*> pure x2 <*> comp env c2
      CasePair v x1 x2 c -> CasePair <$> value env v <*> pure x1 <*> pure x2 <*> comp env c
      App f v -> do
        v' <- value env v
        case f of
          Var g | Just fn <- Map.lookup g (named env), key@(_ : _) <- assumed env fn ->
            case Map.lookup (number fn, key) (specialized env) of
              Just g' -> return (App (Var g') v')
              Nothing
                | Map.findWithDefault 0 (number fn) (depth env) < 2 -> do
                    ok <- spend (size (code fn))
                    if ok then specialize env g fn key v' else return (App f v')
                | otherwise -> return (App f v')
          _ -> (`App` v') <$> value env f
      Handle (Handler h) c -> do
        h' <- handler env h
        n  <- tick
        Handle (Handler h') <$> comp (under n h' env) c
      Handle (Var x) c | Just h <- Map.lookup x (handlers env) -> do
        n <- tick
        Handle (Var x) <$> comp (under n h env) c
      Handle h c -> Handle <$> value env h <*> comp env { known = mempty } c

    value env = \case
      Lit g     -> Lit <$> traverse (value env) g
      Fun x c   -> Fun x <$> comp (outside env) c
      Rec f x c -> Rec f x <$> comp (outside env) c
      Handler h -> Handler <$> handler (outside env) h
      v         -> return v

    outside env = env { known = mempty }

    define x p r b env = do
      n <- tick
      let fn = Function n p r b (performed (named env) b)
      return env { named = Map.insert x fn (named env) }

    assumed env fn = [ (o, n) | o <- Set.toList (ops fn), Just (n, _) <- [Map.lookup o (known env)] ]

    -- g names the function where it is called, so the copy refers to the function by g.
    specialize env g fn key v = do
      x' <- fresh (param fn)
      let env' = env { depth = Map.insertWith (+) (number fn) 1 (depth env) }
      case self fn of
        Nothing -> do
          b <- rename (Map.singleton (param fn) x') (code fn)
          (\b' -> App (Fun x' b') v) <$> comp env' b
        Just r -> do
          g' <- fresh g
          b <- rename (Map.fromList [(param fn, x'), (r, g)]) (code fn)
          b' <- comp env' { specialized = Map.insert (number fn, key) g' (specialized env) } b
          return (App (Rec g' x' b') v)

    -- A handler's clauses run where its handle is, outside the handler.
    handler env h = do
      ret <- traverse (comp env) (retClause h)
      ocs <- mapM (\oc -> (\b -> oc { body = b }) <$> comp env (body oc)) (opClauses h)
      fin <- traverse (traverse (comp env)) (finClause h)
      return h { retClause = ret, opClauses = ocs, finClause = fin }

    under n h env =
      let outer = if all (\oc -> resumesInPlace (cont oc) (body oc)) (opClauses h) then known env else mempty
          enter oc
            | resumption oc == TailResumptive && isDirect (body oc) = Map.insert (op oc) (n, oc)
            | otherwise                                            = Map.delete (op oc)
      in  env { known = foldr enter outer (opClauses h) }

performed :: Map.Map Ident Function -> Comp -> Set.Set Op
performed fs (Comp _ s) = case s of
  Perform o _        -> Set.singleton o
  Do _ c1 c2         -> performed fs c1 <> performed fs c2
  If _ c1 c2         -> performed fs c1 <> performed fs c2
  Case _ _ c1 _ c2   -> performed fs c1 <> performed fs c2
  CasePair _ _ _ c   -> performed fs c
  App (Var f) _      -> foldMap ops (Map.lookup f fs)
  Handle (Handler h) c -> performed fs c <> performed fs (snd (retClause h))
                          <> foldMap (performed fs . body) (opClauses h) <> foldMap (performed fs . snd) (finClause h)
  Handle _ c         -> performed fs c
  _                  -> mempty

-- k is only ever called, and not under a handle, so a resumption runs where the clause runs and the
-- resumed computation sees the same handlers outside the clause's handler as when it was captured.
resumesInPlace :: Ident -> Comp -> Bool
resumesInPlace k (Comp _ s) = case s of
  Return v         -> free v
  Perform _ v      -> free v
  Do _ c1 c2       -> resumesInPlace k c1 && resumesInPlace k c2
  If v c1 c2       -> free v && resumesInPlace k c1 && resumesInPlace k c2
  Case v _ c1 _ c2 -> free v && resumesInPlace k c1 && resumesInPlace k c2
  CasePair v _ _ c -> free v && resumesInPlace k c
  App f v          -> (called f || free f) && free v
  Handle h c       -> free h && not (k `Set.member` freeIn c)
  where
    free v = not (k `Set.member` freeValue v)
    called = \case
      Var f -> f == k
      _     -> False
    freeIn c = freeComp c

freeComp :: Comp -> Set.Set Ident
freeComp (Comp _ s) = case s of
  Return v         -> freeValue v
  Perform _ v      -> freeValue v
  Do _ c1 c2       -> freeComp c1 <> freeComp c2
  If v c1 c2       -> freeValue v <> freeComp c1 <> freeComp c2
  Case v _ c1 _ c2 -> freeValue v <> freeComp c1 <> freeComp c2
  CasePair v _ _ c -> freeValue v <> freeComp c
  App f v          -> freeValue f <> freeValue v
  Handle h c       -> freeValue h <> freeComp c

-- With every binder unique, the variables occurring are a superset of the free ones that is exact
-- for any variable bound outside.
freeValue :: Value -> Set.Set Ident
freeValue = \case
  Lit g     -> foldMap freeValue g
  Var x     -> Set.singleton x
  Prim _    -> mempty
  Fun _ c   -> freeComp c
  Rec _ _ c -> freeComp c
  Handler h -> freeComp (snd (retClause h)) <> foldMap (freeComp . body) (opClauses h)
               <> foldMap (freeComp . snd) (finClause h)
