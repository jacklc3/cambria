{-# LANGUAGE LambdaCase #-}

-- Rewrites the IR before the CPS translation. Every binder is renamed apart first, so no rewrite has
-- to avoid capture: a computation keeps its meaning wherever it moves inside its free variables' scope.
module Compiler.Optimize (optimize) where

import Control.Monad ((>=>))
import Control.Monad.State (State, evalState, state)
import qualified Data.Map as Map
import qualified Data.Set as Set

import Syntax.Core (Ground(..), Ident, Side(..))
import Compiler.IR

type Fresh = State Int

optimize :: Comp -> Comp
optimize c = evalState (pipeline c) 0
  where
    pipeline = rename Map.empty >=> pure . direct . simplify

fresh :: Ident -> Fresh Ident
fresh x = state (\n -> (takeWhile (/= '#') x ++ "#" ++ show n, n + 1))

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
      App f v -> case (value sub f, value sub v) of
        (Fun x c', v')                  -> Comp d (Do x (Comp True (Return v')) c')
        (Prim p, Lit (GPair a b))
          | p `elem` ["fst", "_fst"]    -> Comp d (Return a)
          | p `elem` ["snd", "_snd"]    -> Comp d (Return b)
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

    substitutable x v = case Map.findWithDefault 0 x (uses occ) of
      0 -> True
      1 -> atomic v || not (x `Set.member` underLambda occ) || isFun v
      _ -> atomic v
    isFun = \case
      Fun _ _ -> True
      _       -> False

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
-- nothing: the greatest set whose bodies are direct assuming them.
direct :: Comp -> Comp
direct c0 = rewrite c0
  where
    defs = functions c0
    known = fixpoint (Map.keysSet defs)
    fixpoint s =
      let s' = Set.filter (\f -> directIn s (defs Map.! f)) s
      in  if s' == s then s else fixpoint s'

    rewrite (Comp d s) = let s' = shapeWith s in Comp (d || syntactic s') s'

    shapeWith = \case
      Return v           -> Return (value v)
      Perform o v        -> Perform o (value v)
      Do x c1 c2         -> Do x (rewrite c1) (rewrite c2)
      If v c1 c2         -> If (value v) (rewrite c1) (rewrite c2)
      Case v x1 c1 x2 c2 -> Case (value v) x1 (rewrite c1) x2 (rewrite c2)
      App f v            -> App (value f) (value v)
      Handle h c         -> Handle (value h) (rewrite c)

    value = \case
      Lit g     -> Lit (fmap value g)
      Fun x c   -> Fun x (rewrite c)
      Rec f x c -> Rec f x (rewrite c)
      Handler h -> Handler h
        { retClause = fmap rewrite (retClause h)
        , opClauses = [ oc { body = rewrite (body oc) } | oc <- opClauses h ]
        , finClause = fmap (fmap rewrite) (finClause h)
        }
      v         -> v

    syntactic = shapeDirect known isDirect

    directIn s (Comp d sh) = d || shapeDirect s (directIn s) sh

shapeDirect :: Set.Set Ident -> (Comp -> Bool) -> Shape -> Bool
shapeDirect fs dir = \case
  Return _         -> True
  Perform _ _      -> False
  Do _ c1 c2       -> dir c1 && dir c2
  If _ c1 c2       -> dir c1 && dir c2
  Case _ _ c1 _ c2 -> dir c1 && dir c2
  App (Prim _) _   -> True
  App (Var f) _    -> f `Set.member` fs
  App _ _          -> False
  Handle _ _       -> False
