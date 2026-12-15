{-# LANGUAGE LambdaCase #-}

module Inference.Infer where

import Control.Applicative (liftA2)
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

freshen :: Map.Map Ident ValueType -> Computation -> Infer (Map.Map Ident ValueType, Computation)
freshen sigma c = do
  ren <- Map.traverseWithKey (\p _ -> freshParam p) sigma
  let rho = Map.map TParam ren
      ps  = Map.mapKeys (ren Map.!) sigma
  return (ps, apply (Parameter rho) c)

-- Moves the annotations of c' onto c, which differs from it only in the parameter names freshen renamed.
relabel :: Computation -> Computation' Typed -> Computation' Typed
relabel c c' = case (c, c') of
  (CReturn _ v, CReturn a v')                     -> CReturn a (relabelValue v v')
  (COp _ op v, COp a _ v')                        -> COp a op (relabelValue v v')
  (CDo _ x c1 c2, CDo a _ c1' c2')                -> CDo a x (relabel c1 c1') (relabel c2 c2')
  (CIf _ v c1 c2, CIf a v' c1' c2')               -> CIf a (relabelValue v v') (relabel c1 c1') (relabel c2 c2')
  (CCase _ v x1 c1 x2 c2, CCase a v' _ c1' _ c2') -> CCase a (relabelValue v v') x1 (relabel c1 c1') x2 (relabel c2 c2')
  (CApp _ f v, CApp a f' v')                      -> CApp a (relabelValue f f') (relabelValue v v')
  (CHandle _ h sig b, CHandle a h' _ b')          -> CHandle a (relabelValue h h') sig (relabel b b')
  (CEffect _ op ar b, CEffect a _ _ b')           -> CEffect a op ar (relabel b b')
  (CAnnot _ b t, CAnnot a b' _)                   -> CAnnot a (relabel b b') t
  _ -> error "relabel: the trees differ in shape"

relabelValue :: Value -> Value' Typed -> Value' Typed
relabelValue v v' = case (v, v') of
  (VGround _ g, VGround a g') -> VGround a $ case (g, g') of
    (GPair v1 v2, GPair v1' v2') -> GPair (relabelValue v1 v1') (relabelValue v2 v2')
    (GEither s u, GEither _ u')  -> GEither s (relabelValue u u')
    _                            -> g'
  (VVar _ x, VVar a _)          -> VVar a x
  (VFun _ x c, VFun a _ c')     -> VFun a x (relabel c c')
  (VRec _ f x c, VRec a _ _ c') -> VRec a f x (relabel c c')
  (VHandler _ (Handler (RetClause xr cr) ocs fc), VHandler a (Handler (RetClause _ cr') ocs' fc')) ->
    VHandler a $ Handler (RetClause xr (relabel cr cr'))
      (zipWith (\(op, OpClause x k c) (_, OpClause _ _ c') -> (op, OpClause x k (relabel c c'))) ocs ocs')
      (liftA2 (\(FinClause xf cf) (FinClause _ cf') -> FinClause xf (relabel cf cf')) fc fc')
  (VAnnot _ u t, VAnnot a u' _) -> VAnnot a (relabelValue u u') t
  _ -> error "relabel: the trees differ in shape"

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
  CEffect _ op ar c -> do
    c' <- inferComp c
    let tc = compAnnotation c'
    t <- case Map.lookup op (effectOps (effects tc)) of
      Just ar' -> unify ar ar' >> applySubst tc
      Nothing -> return tc
    return $ CEffect t op ar c'
  CHandle _ v sigma c -> do
    let sig = Map.fromList sigma
        badInst = Map.keysSet sig `Set.intersection` free PV sig
    unless (Set.null badInst) $ throwError
      $ "Parameter witnesses mention bound parameters: " ++ show (Set.toList badInst)
    (sig', c0) <- freshen sig c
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
    c' <- inferComp c0
    let tc = compAnnotation c'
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
    return $ CHandle tOut' v' sigma (relabel c c')
  CAnnot _ c t -> do
    c' <- inferComp c
    unify (compAnnotation c') t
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
    unify (typeOf v') t
    t' <- applySubst t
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
