{-# LANGUAGE LambdaCase #-}

-- Gives each handler written with the function carrier a native form, which keeps the state in a slot
-- of the handler's frame (Native in Compiler.IR, cb-sframe in the prelude). Runs after the optimizer.
--
-- A handler has a native form when:
--   * every leaf of its return clause's tail context returns a function value, fun s -> r;
--   * each operation clause is tail-resumptive (which resumes with the state unchanged), or every leaf
--     of its tail context with continuation k either returns a function
--     value fun s -> b or calls k v, which resumes with the state unchanged; k occurs nowhere else in
--     the tail context, and in each b only as do f <- k v in f s', with f nowhere else, which resumes
--     with state s'; s' may be computed between the two by direct computations that cannot fail or
--     diverge (returns, product cases and calls of total primitives), which are moved before the
--     resumption;
--   * it has no finally clause, or a finally clause f -> f e (then the rest of the clause), or f ->
--     return (fun s0 -> do r <- f w in rest), with f nowhere else.
-- The tail context of a computation is its spine of do bodies, if and case branches and product case
-- bodies; its leaves are what the spine ends in. Without a finally clause, or with the last kind, the
-- native form is only used where the handle's result is applied at once, do g <- with h handle c in g v.
-- Every function the carrier returns is then applied at once to the state, so running the clause
-- with the state as an argument performs the same operations in the same order.
module Compiler.State (natives, freeComp, freeValue) where

import Control.Monad (guard)
import Control.Monad.State (State, evalState, state)
import qualified Data.Set as Set

import qualified Data.Map as Map

import Syntax.Core (Ground(..), Ident)
import Primitives (aliases)
import Compiler.IR

type Fresh = State Int

natives :: Comp -> Comp
natives c = evalState (comp c) 0

fresh :: Fresh Ident
fresh = state (\n -> ("state%" ++ show n, n + 1))

comp :: Comp -> Fresh Comp
comp (Comp d s) = Comp d <$> case s of
  Return v           -> Return <$> value v
  Perform o v        -> Perform o <$> value v
  Do x c1 c2         -> site x <$> comp c1 <*> comp c2
  If v c1 c2         -> If <$> value v <*> comp c1 <*> comp c2
  Case v x1 c1 x2 c2 -> Case <$> value v <*> pure x1 <*> comp c1 <*> pure x2 <*> comp c2
  CasePair v x1 x2 c -> CasePair <$> value v <*> pure x1 <*> pure x2 <*> comp c
  App f v            -> App <$> value f <*> value v
  Handle h c         -> Handle <$> value h <*> comp c

-- Undoes the simplifier's reassociation of do p <- (do g <- with h handle c in g v) in rest, so that
-- the translation sees the handle applied at once.
site :: Ident -> Comp -> Comp -> Shape
site x c1 c2 = case (shape c1, shape c2) of
  (Handle _ _, Do p (Comp d (App (Var g) v)) rest)
    | g == x, not (x `Set.member` (freeValue v <> freeComp rest)) ->
        Do p (Comp False (Do x c1 (Comp d (App (Var g) v)))) rest
  _ -> Do x c1 c2

-- A handler is recognized before its clauses are rewritten, so that its native form is rewritten too.
value :: Value -> Fresh Value
value = \case
  Lit g     -> Lit <$> traverse value g
  Fun x c   -> Fun x <$> comp c
  Rec f x c -> Rec f x <$> comp c
  Handler h -> do
    n   <- recognize h
    ret <- traverse comp (retClause h)
    ocs <- mapM (\oc -> (\b -> oc { body = b }) <$> comp (body oc)) (opClauses h)
    fin <- traverse (traverse comp) (finClause h)
    n'  <- traverse nativeComps n
    return (Handler h { retClause = ret, opClauses = ocs, finClause = fin, native = n' })
  v         -> return v

nativeComps :: Native -> Fresh Native
nativeComps n = do
  let (x, s, r) = stateRet n
  r'  <- comp r
  scs <- mapM (\sc -> (\b -> sc { stateBody = b }) <$> comp (stateBody sc)) (stateClauses n)
  st  <- case start n of
    Applied e after -> Applied <$> value e <*> traverse (traverse comp) after
    Supplied from   -> Supplied <$> traverse (\(s0, w, after) ->
                         (,,) s0 <$> value w <*> traverse (traverse comp) after) from
  return n { stateRet = (x, s, r'), stateClauses = scs, start = st }

recognize :: Handler -> Fresh (Maybe Native)
recognize h = do
  sr <- fresh
  ss <- mapM (const fresh) (opClauses h)
  return $ do
    st <- startOf (finClause h)
    let (xr, cr) = retClause h
    cr' <- carrier Nothing sr cr
    scs <- sequence (zipWith stateClause ss (opClauses h))
    return (Native (xr, sr, cr') scs st)

-- The IR's tail-resumptive clauses already return the value they resume with.
stateClause :: Ident -> OpClause -> Maybe StateClause
stateClause s oc
  | resumption oc == TailResumptive =
      Just (StateClause (op oc) (arg oc) s (cont oc) TailResumptive True (body oc))
stateClause s oc = do
  let k = cont oc
  b <- carrier (Just k) s (body oc)
  let kind | tailCalls k b = TailResumptive
           | otherwise     = Many
      b' = if kind == TailResumptive then tailReturns k b else b
  return (StateClause (op oc) (arg oc) s k kind False b')

startOf :: Maybe (Ident, Comp) -> Maybe Start
startOf = \case
  Nothing -> Just (Supplied Nothing)
  Just (f, c) -> case applied f c of
    Just (e, after) -> Just (Applied e after)
    Nothing -> case shape c of
      Return (Fun s0 b) -> (\(w, after) -> Supplied (Just (s0, w, after))) <$> applied f b
      _                 -> Nothing
  where
    applied f (Comp _ s) = case s of
      App (Var g) e | g == f, notIn e -> Just (e, Nothing)
      Do r (Comp _ (App (Var g) e)) rest
        | g == f, notIn e, not (f `Set.member` freeComp rest) -> Just (e, Just (r, rest))
      _ -> Nothing
      where notIn e = not (f `Set.member` freeValue e)

-- The clause with its state as the argument s: each leaf fun si -> b becomes b with si bound to s,
-- and each leaf k v resumes with s. k is the continuation of an operation clause.
carrier :: Maybe Ident -> Ident -> Comp -> Maybe Comp
carrier k s (Comp _ sh) = case sh of
  Do x _ _ | bound x -> Nothing
  Case _ x1 _ x2 _ | bound x1 || bound x2 -> Nothing
  CasePair _ x1 x2 _ | bound x1 || bound x2 -> Nothing
  Return (Fun si _) | bound si -> Nothing
  Do x c1 c2 | absent (freeComp c1) -> do
    c2' <- carrier k s c2
    return (Comp (isDirect c1 && isDirect c2') (Do x c1 c2'))
  If v c1 c2 | absent (freeValue v) -> do
    c1' <- carrier k s c1
    c2' <- carrier k s c2
    return (Comp (isDirect c1' && isDirect c2') (If v c1' c2'))
  Case v x1 c1 x2 c2 | absent (freeValue v) -> do
    c1' <- carrier k s c1
    c2' <- carrier k s c2
    return (Comp (isDirect c1' && isDirect c2') (Case v x1 c1' x2 c2'))
  CasePair v x1 x2 c | absent (freeValue v) -> do
    c' <- carrier k s c
    return (Comp (isDirect c') (CasePair v x1 x2 c'))
  Return (Fun si b) -> do
    b' <- maybe (Just b) (`resumes` b) k
    return (Comp (isDirect b') (Do si (Comp True (Return (Var s))) b'))
  App (Var f) v | Just f == k, absent (freeValue v) -> Just (resume f v (Var s))
  _ -> Nothing
  where
    absent fv = maybe True (`Set.notMember` fv) k
    bound x = Just x == k

resume :: Ident -> Value -> Value -> Comp
resume k v s = Comp False (App (Var k) (Lit (GPair v s)))

-- Rewrites each do f <- k v in f s' to a call of k on (v, s'), failing if k occurs any other way.
resumes :: Ident -> Comp -> Maybe Comp
resumes k = go
  where
    go (Comp d s) = case s of
      Do f (Comp _ (App (Var g) v)) c2 | g == k -> do
        (pre, w, rest) <- applied f c2
        let fine x = not (x `Set.member` (freeValue v <> freeValue w))
        guard (fine k && fine f)
        core <- case rest of
          Nothing        -> Just (resume k v w)
          Just (p, c3)
            | f `Set.member` freeComp c3 -> Nothing
            | otherwise -> Comp False . Do p (resume k v w) <$> go c3
        return (foldr ($) core pre)
      Return v           -> Comp d . Return <$> val v
      Perform o v        -> Comp d . Perform o <$> val v
      Do x c1 c2
        | x == k         -> (\c1' -> Comp d (Do x c1' c2)) <$> go c1
        | otherwise      -> (\c1' c2' -> Comp d (Do x c1' c2')) <$> go c1 <*> go c2
      If v c1 c2         -> (\v' c1' c2' -> Comp d (If v' c1' c2')) <$> val v <*> go c1 <*> go c2
      Case v x1 c1 x2 c2 ->
        (\v' c1' c2' -> Comp d (Case v' x1 c1' x2 c2'))
          <$> val v <*> under x1 c1 <*> under x2 c2
      CasePair v x1 x2 c ->
        (\v' c' -> Comp d (CasePair v' x1 x2 c')) <$> val v <*> (if k `elem` [x1, x2] then Just c else go c)
      App f v            -> (\f' v' -> Comp d (App f' v')) <$> val f <*> val v
      Handle h c         -> (\h' c' -> Comp d (Handle h' c')) <$> val h <*> go c
    applied f (Comp _ s) = case s of
      App (Var f') w | f' == f -> Just ([], w, Nothing)
      Do p (Comp _ (App (Var f') w)) rest | f' == f -> Just ([], w, Just (p, rest))
      Do y c c2
        | total c, y /= f, y /= k, not (any (`Set.member` freeComp c) [f, k]) ->
            (\(pre, w, rest) -> (Comp False . Do y c : pre, w, rest)) <$> applied f c2
      CasePair u y1 y2 c2
        | all (`notElem` [f, k]) [y1, y2], not (any (`Set.member` freeValue u) [f, k]) ->
            (\(pre, w, rest) -> (Comp False . CasePair u y1 y2 : pre, w, rest)) <$> applied f c2
      _ -> Nothing
    under x c = if x == k then Just c else go c
    val = \case
      Var x | x == k -> Nothing
      Lit g          -> Lit <$> traverse val g
      Fun x c        -> Fun x <$> under x c
      Rec f x c
        | f == k     -> Just (Rec f x c)
        | otherwise  -> Rec f x <$> under x c
      Handler h      -> do
        let (xr, cr) = retClause h
        cr' <- under xr cr
        ocs <- mapM (\oc -> if arg oc == k || cont oc == k then Just oc
                            else (\b -> oc { body = b }) <$> go (body oc)) (opClauses h)
        fin <- traverse (\(xf, cf) -> (,) xf <$> under xf cf) (finClause h)
        return (Handler h { retClause = (xr, cr'), opClauses = ocs, finClause = fin, native = Nothing })
      v              -> Just v

-- Performs nothing and cannot fail or diverge.
total :: Comp -> Bool
total (Comp d s) = d && case s of
  Return _           -> True
  Do _ c1 c2         -> total c1 && total c2
  If _ c1 c2         -> total c1 && total c2
  Case _ _ c1 _ c2   -> total c1 && total c2
  CasePair _ _ _ c   -> total c
  App (Prim p) _     -> Map.findWithDefault p p aliases `elem` totalPrimitives
  _                  -> False

totalPrimitives :: [Ident]
totalPrimitives =
  [ "+", "-", "*", "max", "/", "++", "<", ">", "<=", ">=", "&&", "||", "==", "/=", "hash", "fst", "snd"
  , "insert", "remove", "member", "winsert", "wremove", "wmember", "::", "null", "_uncons" ]

-- Every path ends in a call of k, and k occurs nowhere else.
tailCalls :: Ident -> Comp -> Bool
tailCalls k (Comp _ s) = case s of
  App (Var f) v | f == k -> not (k `Set.member` freeValue v)
  Do x c1 c2             -> not (k `Set.member` freeComp c1) && x /= k && tailCalls k c2
  If v c1 c2             -> not (k `Set.member` freeValue v) && tailCalls k c1 && tailCalls k c2
  Case v x1 c1 x2 c2     ->
    not (k `Set.member` freeValue v) && x1 /= k && x2 /= k && tailCalls k c1 && tailCalls k c2
  CasePair v x1 x2 c     -> not (k `Set.member` freeValue v) && x1 /= k && x2 /= k && tailCalls k c
  _                      -> False

tailReturns :: Ident -> Comp -> Comp
tailReturns k (Comp d s) = case s of
  App (Var f) v | f == k -> Comp True (Return v)
  Do x c1 c2             -> let c2' = tailReturns k c2 in Comp (isDirect c1 && isDirect c2') (Do x c1 c2')
  If v c1 c2             -> branches (If v) c1 c2
  Case v x1 c1 x2 c2     -> branches (\c1' c2' -> Case v x1 c1' x2 c2') c1 c2
  CasePair v x1 x2 c     -> let c' = tailReturns k c in Comp (isDirect c') (CasePair v x1 x2 c')
  _                      -> Comp d s
  where
    branches f c1 c2 =
      let c1' = tailReturns k c1
          c2' = tailReturns k c2
      in  Comp (isDirect c1' && isDirect c2') (f c1' c2')

freeComp :: Comp -> Set.Set Ident
freeComp (Comp _ s) = case s of
  Return v           -> freeValue v
  Perform _ v        -> freeValue v
  Do x c1 c2         -> freeComp c1 <> Set.delete x (freeComp c2)
  If v c1 c2         -> freeValue v <> freeComp c1 <> freeComp c2
  Case v x1 c1 x2 c2 -> freeValue v <> Set.delete x1 (freeComp c1) <> Set.delete x2 (freeComp c2)
  CasePair v x1 x2 c -> freeValue v <> Set.delete x1 (Set.delete x2 (freeComp c))
  App f v            -> freeValue f <> freeValue v
  Handle h c         -> freeValue h <> freeComp c

freeValue :: Value -> Set.Set Ident
freeValue = \case
  Lit g     -> foldMap freeValue g
  Var x     -> Set.singleton x
  Prim _    -> mempty
  Fun x c   -> Set.delete x (freeComp c)
  Rec f x c -> Set.delete f (Set.delete x (freeComp c))
  Handler h ->
    let (xr, cr) = retClause h
    in  Set.delete xr (freeComp cr)
        <> foldMap (\oc -> Set.delete (cont oc) (Set.delete (arg oc) (freeComp (body oc)))) (opClauses h)
        <> foldMap (\(xf, cf) -> Set.delete xf (freeComp cf)) (finClause h)
