{-# LANGUAGE LambdaCase #-}

module Inference.Infer where

import Control.Monad (foldM, unless)
import Control.Monad.Except (throwError)
import Control.Monad.Reader (asks, local)
import qualified Data.Map as Map
import qualified Data.Set as Set

import Syntax.Core
import Inference.Monad
import Inference.Unify (unify)
import Primitives (inbuiltOps, initialCtx)
import Inference.Effects
import Inference.Substitutable

-- Returns the program annotated with the type and effect row of every node, under the final substitution.
infer :: Computation -> Either String (Computation' Typed, CompType)
infer c = runInfer initialCtx $ do
  c' <- inferComp c
  let prims = Map.fromList inbuiltOps
  mapM_ (\(op, ar) -> case Map.lookup op prims of
    Just ar' -> unify ar ar'
    Nothing  -> return ()) (Map.toList (effectOps (effects (compAnnotation c'))))
  tc' <- applySubst (compAnnotation c')
  typed <- reannotate <$> substitution <*> substitution <*> pure c'
  return (typed, tc'{ effects = closeEffects (effects tc') })

lookupVariable :: Ident -> Infer ValueType
lookupVariable x = do
  ctx <- asks variables
  case Map.lookup x ctx of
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
extendVariable x sc = local (\env -> env { variables = Map.insert x sc (variables env) })

generalizeComp :: CompType -> Infer Scheme
generalizeComp tc = do
  ctx <- asks variables
  ctx' <- applySubst ctx
  tc' <- applySubst tc
  let genTV = free TV (value tc') Set.\\ (free TV ctx' <> free TV (effects tc'))
      genEV = free EV (value tc') Set.\\ (free EV ctx' <> free EV (effects tc'))
  return $ Forall genTV genEV (value tc')

-- Gives each parameter a handler binds a fresh name: returns the witnesses under the fresh names, and the renaming.
freshen :: Map.Map Ident ValueType -> Infer (Map.Map Ident ValueType, Map.Map Ident ValueType)
freshen sigma = do
  ren <- Map.traverseWithKey (\p _ -> freshParam p) sigma
  return (Map.mapKeys (ren Map.!) sigma, Map.map TParam ren)

-- Inner handlers' parameters shadow outer ones of the same name.
extendParams :: Map.Map Ident ValueType -> Infer a -> Infer a
extendParams rho = local (\env -> env { params = rho `Map.union` params env })

-- A type written in the program, with its parameters renamed to the fresh ones they stand for.
renameParams :: Substitutable a => a -> Infer a
renameParams t = do
  rho <- asks params
  return (apply (Parameter rho) t)

typeOf :: Value' Typed -> ValueType
typeOf = valueAnnotation

inferComp :: Computation -> Infer (Computation' Typed)
inferComp = \case
  CReturn _ v -> do
    v' <- inferValue v
    e <- freshEffects mempty
    return $ CReturn (TComp (typeOf v') e) v'
  CApp _ f v -> do
    f' <- inferValue f
    t1 <- fresh
    t2 <- fresh
    e2 <- freshEffects mempty
    unify (typeOf f') (TFun t1 (TComp t2 e2))
    t1' <- applySubst t1
    v' <- checkValue v t1'
    t <- applySubst (TComp t2 e2)
    return $ CApp t f' v'
  COp _ op v -> do
    v' <- inferValue v
    t1 <- fresh
    e1 <- freshEffects mempty
    t <- applySubst (TComp t1 (addEffectOps (Map.singleton op (Arity (typeOf v') t1)) e1))
    return $ COp t op v'
  CDo _ x c1 c2 -> do
    c1' <- inferComp c1
    let t1 = compAnnotation c1'
    sc <- generalizeComp t1
    c2' <- extendVariable x sc (inferComp c2)
    unify (effects t1) (effects (compAnnotation c2'))
    t <- applySubst (compAnnotation c2')
    return $ CDo t x c1' c2'
  CIf _ v c1 c2 -> do
    v' <- checkValue v TBool
    c1' <- inferComp c1
    c2' <- inferComp c2
    unify (compAnnotation c1') (compAnnotation c2')
    t <- applySubst (compAnnotation c1')
    return $ CIf t v' c1' c2'
  CCase _ v x1 c1 x2 c2 -> do
    tl <- fresh
    tr <- fresh
    v' <- checkValue v (TEither tl tr)
    tl' <- applySubst tl
    tr' <- applySubst tr
    c1' <- extendVariable x1 (Forall mempty mempty tl') (inferComp c1)
    c2' <- extendVariable x2 (Forall mempty mempty tr') (inferComp c2)
    unify (compAnnotation c1') (compAnnotation c2')
    t <- applySubst (compAnnotation c1')
    return $ CCase t v' x1 c1' x2 c2'
  CCasePair _ v x1 x2 c -> do
    t1 <- fresh
    t2 <- fresh
    v' <- checkValue v (TPair t1 t2)
    t1' <- applySubst t1
    t2' <- applySubst t2
    c' <- extendVariable x1 (Forall mempty mempty t1')
      $ extendVariable x2 (Forall mempty mempty t2')
      $ inferComp c
    return $ CCasePair (compAnnotation c') v' x1 x2 c'
  CEffect _ op ar c -> do
    c' <- inferComp c
    let tc = compAnnotation c'
    ar0 <- renameParams ar
    t <- case Map.lookup op (effectOps (effects tc)) of
      Just ar' -> unify ar0 ar' >> applySubst tc
      Nothing -> return tc
    return $ CEffect t op ar c'
  CHandle _ v sigma c -> do
    sig <- renameParams (Map.fromList sigma)
    let badInst = Map.keysSet sig `Set.intersection` free PV sig
    unless (Set.null badInst) $ throwError
      $ "Parameter witnesses mention bound parameters: " ++ show (Set.toList badInst)
    (sig', rho) <- freshen sig
    v' <- inferValue v
    let tv = typeOf v'
    tInVal <- fresh
    tOutVal <- fresh
    eIn <- freshEffects mempty
    eOut <- freshEffects mempty
    unify tv (THandler (TComp tInVal eIn) (TComp tOutVal eOut))
    ~(THandler tIn tOut) <- applySubst tv
    -- Before unifying the body's operations into the row
    let handled = Map.keysSet (effectOps (effects tIn))
    c' <- extendParams rho (inferComp c)
    let tc = compAnnotation c'
    unify (nullifyEffects (effects tIn)) (effects tOut)
    tIn' <- applySubst tIn
    unify (apply (Parameter sig') tc) tIn'
    ctx' <- applySubst =<< asks variables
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
    return $ CHandle tOut' v' sigma c'
  CAnnot _ c t -> do
    c' <- inferComp c
    unify (compAnnotation c') =<< renameParams t
    t' <- applySubst (compAnnotation c')
    return $ CAnnot t' c' t

inferValue :: Value -> Infer (Value' Typed)
inferValue = \case
  VVar _ x -> do
    t <- lookupVariable x
    return $ VVar t x
  VGround _ g -> case g of
    GInt i    -> return $ VGround TInt (GInt i)
    GBool b   -> return $ VGround TBool (GBool b)
    GString s -> return $ VGround TString (GString s)
    GDouble d -> return $ VGround TDouble (GDouble d)
    GUnit     -> return $ VGround TUnit GUnit
    GPair v1 v2 -> do
      v1' <- inferValue v1
      v2' <- inferValue v2
      t <- applySubst (TPair (typeOf v1') (typeOf v2'))
      return $ VGround t (GPair v1' v2')
    GEither L v1 -> do
      v1' <- inferValue v1
      t2 <- fresh
      return $ VGround (TEither (typeOf v1') t2) (GEither L v1')
    GEither R v2 -> do
      t1 <- fresh
      v2' <- inferValue v2
      return $ VGround (TEither t1 (typeOf v2')) (GEither R v2')
  VFun _ x c -> do
    t1 <- fresh
    c' <- extendVariable x (Forall mempty mempty t1) (inferComp c)
    t <- applySubst (TFun t1 (compAnnotation c'))
    return $ VFun t x c'
  VRec _ f x c -> do
    t1 <- fresh
    t2 <- fresh
    e2 <- freshEffects mempty
    c' <- extendVariable f (Forall mempty mempty (TFun t1 (TComp t2 e2)))
          $ extendVariable x (Forall mempty mempty t1)
          $ inferComp c
    unify (compAnnotation c') (TComp t2 e2)
    t <- applySubst (TFun t1 (compAnnotation c'))
    return $ VRec t f x c'
  VHandler _ (Handler (RetClause xr cr) opClauses finClause) -> do
    let processOpClause (ops, hOut, cs) (op, OpClause x k cOp) = do
          opArg <- fresh
          opRet <- fresh
          cOp' <- extendVariable x (Forall mempty mempty opArg)
                  $ extendVariable k (Forall mempty mempty (TFun opRet hOut))
                  $ inferComp cOp
          unify (compAnnotation cOp') hOut
          hOut' <- applySubst hOut
          ops' <- applySubst (Map.insert op (Arity opArg opRet) ops)
          return (ops', hOut', (op, OpClause x k cOp') : cs)

    hInVal <- fresh
    cr' <- extendVariable xr (Forall mempty mempty hInVal) (inferComp cr)
    (ops, opsOut, ocs) <- foldM processOpClause (mempty, compAnnotation cr', []) opClauses
    eIn <- freshEffects ops
    (finOut, fc') <- case finClause of
      Nothing -> return (opsOut, Nothing)
      Just (FinClause xf cf) -> do
        cf' <- extendVariable xf (Forall mempty mempty (value opsOut)) (inferComp cf)
        unify (effects (compAnnotation cf')) (effects opsOut)
        finOut <- applySubst (compAnnotation cf')
        return (finOut, Just (FinClause xf cf'))
    t <- applySubst (THandler (TComp hInVal eIn) finOut)
    return $ VHandler t (Handler (RetClause xr cr') (reverse ocs) fc')
  VAnnot _ v t -> do
    v' <- inferValue v
    t0 <- renameParams t
    unify (typeOf v') t0
    t' <- applySubst t0
    return $ VAnnot t' v' t

checkValue :: Value -> ValueType -> Infer (Value' Typed)
checkValue v t = do
  v' <- inferValue v
  unify (typeOf v') t
  return v'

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
