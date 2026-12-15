{-# LANGUAGE LambdaCase #-}

module Interpreter.GC (collect) where

import Data.Monoid (Any(..))
import qualified Data.Map as Map
import qualified Data.Set as Set

import Syntax.Core
import qualified Interpreter.Value as R
import Interpreter.Value (Env(..))

type Live  = Set.Set R.Name
type Sweep a = (Any, a)

collect :: R.Cont -> R.Cont
collect k =
  let saturate live =
        let live' = markCont live k
        in if live' == live then live else saturate live'
  in snd (sweepCont (saturate Set.empty) k)

markCont :: Live -> R.Cont -> Live
markCont marked = foldMap $ \case
  R.FDo x c e   -> markComp marked (Set.singleton x) e c
  R.FHandle h e -> markHandler marked Set.empty e h

markValue :: Live -> R.Value -> Live
markValue marked = \case
  R.VName a             -> Set.singleton a
  R.VGround g           -> foldMap (markValue marked) g
  R.VMap es             -> foldMap (\(k, x) -> markValue marked k <> markValue marked x) es
  R.VList xs            -> foldMap (markValue marked) xs
  R.VWeak w             -> foldMap (markValue marked) (Map.restrictKeys w marked)
  R.VClosure x c e      -> markComp marked (Set.singleton x) e c
  R.VRecClosure g x c e -> markComp marked (Set.fromList [g, x]) e c
  R.VHandlerClosure h e -> markHandler marked Set.empty e h
  R.VCont k             -> markCont marked k
  R.VPrim _             -> mempty

markSyntax :: Live -> Set.Set Ident -> Env -> Value -> Live
markSyntax marked bound env@(Env m) = \case
  VGround _ g  -> foldMap (markSyntax marked bound env) g
  VVar _ x
    | x `Set.member` bound -> mempty
    | otherwise            -> foldMap (markValue marked) (Map.lookup x m)
  VAnnot _ a _ -> markSyntax marked bound env a
  VFun _ x c   -> markComp marked (Set.insert x bound) env c
  VRec _ g x c -> markComp marked (Set.insert g (Set.insert x bound)) env c
  VHandler _ h -> markHandler marked bound env h

markComp :: Live -> Set.Set Ident -> Env -> Computation -> Live
markComp marked bound env = \case
  CReturn _ a           -> mv bound a
  COp _ _ a             -> mv bound a
  CDo _ x c1 c2         -> mc bound c1 <> mc (Set.insert x bound) c2
  CIf _ a c1 c2         -> mv bound a <> mc bound c1 <> mc bound c2
  CCase _ a x1 c1 x2 c2 -> mv bound a <> mc (Set.insert x1 bound) c1 <> mc (Set.insert x2 bound) c2
  CCasePair _ a x1 x2 c -> mv bound a <> mc (Set.insert x1 (Set.insert x2 bound)) c
  CApp _ a b            -> mv bound a <> mv bound b
  CHandle _ a _ c       -> mv bound a <> mc bound c
  CEffect _ _ _ c       -> mc bound c
  CAnnot _ c _          -> mc bound c
  where
    mv b = markSyntax marked b env
    mc b = markComp marked b env

markHandler :: Live -> Set.Set Ident -> Env -> Handler -> Live
markHandler marked bound env (Handler (RetClause xr cr) ocs fc) =
  markComp marked (Set.insert xr bound) env cr
    <> foldMap (\(_, OpClause x k c) -> markComp marked (Set.insert x (Set.insert k bound)) env c) ocs
    <> foldMap (\(FinClause x c) -> markComp marked (Set.insert x bound) env c) fc

share :: (a -> Sweep a) -> a -> Sweep a
share rebuild x = case rebuild x of
  swept@(Any True, _) -> swept
  _                   -> (Any False, x)

sweepValue :: Live -> R.Value -> Sweep R.Value
sweepValue lv = share $ \case
  R.VGround g           -> R.VGround <$> traverse (sweepValue lv) g
  R.VMap es             -> R.VMap <$> traverse (\(k, x) -> (,) <$> sweepValue lv k <*> sweepValue lv x) es
  R.VList xs            -> R.VList <$> traverse (sweepValue lv) xs
  R.VClosure x c e      -> R.VClosure x c <$> sweepEnv lv e
  R.VRecClosure g x c e -> R.VRecClosure g x c <$> sweepEnv lv e
  R.VHandlerClosure h e -> R.VHandlerClosure h <$> sweepEnv lv e
  R.VCont k             -> R.VCont <$> sweepCont lv k
  R.VWeak m             -> (Any (Map.size survivors < Map.size m), R.VWeak)
                             <*> traverse (sweepValue lv) survivors
                             where survivors = Map.restrictKeys m lv
  v                     -> return v

sweepCont :: Live -> R.Cont -> Sweep R.Cont
sweepCont lv = share $ traverse $ share $ \case
  R.FDo x c e   -> R.FDo x c <$> sweepEnv lv e
  R.FHandle h e -> R.FHandle h <$> sweepEnv lv e

sweepEnv :: Live -> Env -> Sweep Env
sweepEnv lv = share $ \(Env e) -> Env <$> traverse (sweepValue lv) e
