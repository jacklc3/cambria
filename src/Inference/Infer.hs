{-# LANGUAGE LambdaCase #-}

module Inference.Infer where

import Control.Monad (foldM, unless)
import Control.Monad.Except (throwError)
import Control.Monad.Reader (ask, local)
import qualified Data.Map as Map
import qualified Data.Set as Set

import Syntax.Core
import Inference.Monad
import Inference.Unify (unify)
import Primitives (inbuiltOps, initialCtx)
import Inference.Effects
import Inference.Substitutable

infer :: Computation -> Either String CompType
infer c = runInfer initialCtx $ do
  tc <- inferComp c
  let prims = Map.fromList inbuiltOps
  mapM_ (\(op, ar) -> case Map.lookup op prims of
    Just ar' -> unify ar ar'
    Nothing  -> return ()) (Map.toList (effectOps (effects tc)))
  tc' <- applySubst tc
  return tc'{ effects = closeEffects (effects tc') }

lookupVariable :: Ident -> Infer ValueType
lookupVariable x = do
  variables <- ask
  case Map.lookup x variables of
    Just sc -> do
      t <- instantiate sc
      applySubst t
    Nothing     -> throwError $ "Unbound variable: " ++ x

instantiate :: Scheme -> Infer ValueType
instantiate (Forall tv ev t) = do
  st <- traverse (const fresh) (Map.fromSet id tv)
  se <- traverse (const (freshEffects mempty)) (Map.fromSet id ev)
  return $ apply (Effect se) $ apply (Type st) t

extendVariable :: Ident -> Scheme -> Infer a -> Infer a
extendVariable x sc = local (Map.insert x sc)

generalizeComp :: CompType -> Infer Scheme
generalizeComp tc = do
  ctx <- ask
  ctx' <- applySubst ctx
  tc' <- applySubst tc
  let genTV = free TV (value tc') Set.\\ (free TV ctx' <> free TV (effects tc'))
      genEV = free EV (value tc') Set.\\ (free EV ctx' <> free EV (effects tc'))
  return $ Forall genTV genEV (value tc')

generalizeValue :: ValueType -> Infer Scheme
generalizeValue t = generalizeComp (TComp t (Closed mempty))

freshen :: Map.Map Ident ValueType -> Computation -> Infer (Map.Map Ident ValueType, Computation)
freshen sigma c = do
  ren <- Map.traverseWithKey (\p _ -> freshParam p) sigma
  let rho = Map.map TParam ren
      ps  = Map.mapKeys (ren Map.!) sigma
  return (ps, apply (Parameter rho) c)

inferComp :: Computation -> Infer CompType
inferComp = \case
  CReturn v -> do
    tv <- inferValue v
    e <- freshEffects mempty
    return $ TComp tv e
  CApp f v -> do
    tf <- inferValue f
    t1 <- fresh
    t2 <- fresh
    e2 <- freshEffects mempty
    unify tf (TFun t1 (TComp t2 e2))
    t1' <- applySubst t1
    checkValue v t1'
    applySubst (TComp t2 e2)
  COp op v -> do
    tv <- inferValue v
    t1 <- fresh
    e1 <- freshEffects mempty
    applySubst (TComp t1 (addEffectOps (Map.singleton op (Arity tv t1)) e1))
  CDo x c1 c2 -> do
    t1 <- inferComp c1
    sc <- generalizeComp t1
    t2 <- extendVariable x sc (inferComp c2)
    unify (effects t1) (effects t2)
    applySubst t2
  CIf v c1 c2 -> do
    checkValue v TBool
    t1 <- inferComp c1
    t2 <- inferComp c2
    unify t1 t2
    applySubst t1
  CCase v x1 c1 x2 c2 -> do
    tl <- fresh
    tr <- fresh
    checkValue v (TEither tl tr)
    tl' <- applySubst tl
    tr' <- applySubst tr
    t1 <- extendVariable x1 (Forall mempty mempty tl') (inferComp c1)
    t2 <- extendVariable x2 (Forall mempty mempty tr') (inferComp c2)
    unify t1 t2
    applySubst t1
  -- the scrutinee is a value, so its components generalise as under a do
  CCasePair v x1 x2 c -> do
    t1 <- fresh
    t2 <- fresh
    checkValue v (TPair t1 t2)
    sc1 <- generalizeValue t1
    sc2 <- generalizeValue t2
    extendVariable x1 sc1 $ extendVariable x2 sc2 $ inferComp c
  CEffect op ar c -> do
    tc <- inferComp c
    case Map.lookup op (effectOps (effects tc)) of
      Just ar' -> unify ar ar' >> applySubst tc
      Nothing -> return tc
  CHandle v sigma c -> do
    let sig = Map.fromList sigma
        badInst = Map.keysSet sig `Set.intersection` free PV sig
    unless (Set.null badInst) $ throwError
      $ "Parameter witnesses mention bound parameters: " ++ show (Set.toList badInst)
    (sig', c') <- freshen sig c
    tv <- inferValue v
    tInVal <- fresh
    tOutVal <- fresh
    eIn <- freshEffects mempty
    eOut <- freshEffects mempty
    unify tv (THandler (TComp tInVal eIn) (TComp tOutVal eOut))
    ~(THandler tIn tOut) <- applySubst tv
    -- Before unifying the body's operations into the row
    let handled = Map.keysSet (effectOps (effects tIn))
    tc <- inferComp c'
    unify (nullifyEffects (effects tIn)) (effects tOut)
    tIn' <- applySubst tIn
    unify (apply (Parameter sig') tc) tIn'
    ctx' <- applySubst =<< ask
    tOut' <- applySubst tOut
    let escaped = Map.keysSet sig' `Set.intersection` (free PV ctx' <> free PV tOut')
    unless (Set.null escaped) $ throwError
      $ "Type parameters " ++ unwords (map (show . TParam) (Set.toList escaped))
        ++ " escape the handler"
    tc' <- applySubst tc
    let forwarded = effectOps (effects tc') `Map.withoutKeys` handled
        escaped   = mentionsEffects (Map.keysSet sig') forwarded
                  <> mentionsValue (Map.keysSet sig') (value tc')
    unless (Set.null escaped) $ throwError
      $ "Escaped operations " ++ show (Set.toList escaped)
        ++ " mention parameters bound by this handler"
    return tOut'
  CAnnot c t -> do
    t' <- inferComp c
    unify t' t
    applySubst t'

inferValue :: Value -> Infer ValueType
inferValue = \case
  VVar x    -> lookupVariable x
  VGround g -> case g of
    GInt _    -> return TInt
    GBool _   -> return TBool
    GString _ -> return TString
    GDouble _ -> return TDouble
    GUnit     -> return TUnit
    GPair v1 v2 -> do
      t1 <- inferValue v1
      t2 <- inferValue v2
      applySubst (TPair t1 t2)
    GEither L v1 -> do
      t1 <- inferValue v1
      t2 <- fresh
      return $ TEither t1 t2
    GEither R v2 -> do
      t1 <- fresh
      t2 <- inferValue v2
      return $ TEither t1 t2
  VFun x c -> do
    t1 <- fresh
    t2 <- extendVariable x (Forall mempty mempty t1) (inferComp c)
    applySubst (TFun t1 t2)
  VRec f x c -> do
    t1 <- fresh
    t2 <- fresh
    e2 <- freshEffects mempty
    tBody <- extendVariable f (Forall mempty mempty (TFun t1 (TComp t2 e2)))
             $ extendVariable x (Forall mempty mempty t1)
             $ inferComp c
    unify tBody (TComp t2 e2)
    applySubst (TFun t1 tBody)
  VHandler (Handler (RetClause xr cr) opClauses finClause) -> do
    let processOpClause (ops, hOut) (op, OpClause x k cOp) = do
          opArg <- fresh
          opRet <- fresh
          opOut <- extendVariable x (Forall mempty mempty opArg)
                   $ extendVariable k (Forall mempty mempty (TFun opRet hOut))
                   $ inferComp cOp
          unify opOut hOut
          hOut' <- applySubst hOut
          ops' <- applySubst (Map.insert op (Arity opArg opRet) ops)
          return (ops', hOut')

    hInVal <- fresh
    retOut <- extendVariable xr (Forall mempty mempty hInVal) (inferComp cr)
    (ops, opsOut) <- foldM processOpClause (mempty, retOut) opClauses
    eIn <- freshEffects ops
    finOut <- case finClause of
      Nothing -> return opsOut
      Just (FinClause xf cf) -> do
        finOut <- extendVariable xf (Forall mempty mempty (value opsOut)) (inferComp cf)
        unify (effects finOut) (effects opsOut)
        applySubst finOut
    applySubst (THandler (TComp hInVal eIn) finOut)
  VAnnot v t -> do
    t' <- inferValue v
    unify t' t
    applySubst t

checkValue :: Value -> ValueType -> Infer ()
checkValue v t = do
  t' <- inferValue v
  unify t' t

mentionsEffects :: Set.Set Ident -> Map.Map Op Arity -> Set.Set Op
mentionsEffects ps = Map.keysSet . Map.filter (not . Set.disjoint ps . free PV)

mentionsComp :: Set.Set Ident -> CompType -> Set.Set Op
mentionsComp ps (TComp t e) = mentionsValue ps t <> mentionsEffects ps (effectOps e)

mentionsValue :: Set.Set Ident -> ValueType -> Set.Set Op
mentionsValue ps = \case
  TPair t1 t2    -> mentionsValue ps t1 <> mentionsValue ps t2
  TEither t1 t2  -> mentionsValue ps t1 <> mentionsValue ps t2
  TMap t1 t2     -> mentionsValue ps t1 <> mentionsValue ps t2
  TWeak t        -> mentionsValue ps t
  TList t        -> mentionsValue ps t
  TFun t1 t2     -> mentionsValue ps t1 <> mentionsComp ps t2
  THandler t1 t2 -> mentionsComp ps t1 <> mentionsComp ps t2
  _              -> mempty
