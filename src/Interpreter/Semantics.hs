{-# LANGUAGE LambdaCase #-}

module Interpreter.Semantics where

import Syntax.Core
import qualified Interpreter.Value as R
import Interpreter.Value (Env(..))
import qualified Data.Map as Map

find :: Ident -> Env -> R.Value
find x (Env env) =
  case Map.lookup x env of
    Just v  -> v
    Nothing -> error $ "Unbound variable: " ++ x

def :: Ident -> R.Value -> Env -> Env
def x v (Env env) = Env (Map.insert x v env)

data Result
  = Pure R.Value
  | Impure Op R.Value R.Cont

instance Show Result where
  show (Pure v)         = "Pure: " ++ show v
  show (Impure op v _)  = "Impure: !" ++ op ++ " " ++ show v

eval :: Env -> R.Cont -> Computation -> Result
eval env k = \case
  CReturn _ v ->
    resume k (evalValue env v)
  CApp _ f v ->
    case evalValue env f of
      R.VClosure x c cEnv ->
        let newEnv = def x (evalValue env v) cEnv
        in  eval newEnv k c
      self@(R.VRecClosure g x c cEnv) ->
        let newEnv = def x (evalValue env v) (def g self cEnv)
        in  eval newEnv k c
      R.VCont k'   -> resume (k' ++ k) (evalValue env v)
      R.VPrim prim -> resume k $! prim (evalValue env v)
      _            -> error $ "Non-function in application: " ++ show f
  CIf _ b c1 c2 ->
    case evalValue env b of
      R.VGround (GBool True)  -> eval env k c1
      R.VGround (GBool False) -> eval env k c2
      v                       -> error $ "Non-boolean in if condition: " ++ show v
  CCase _ e x1 c1 x2 c2 ->
    case evalValue env e of
      R.VGround (GEither L v) -> eval (def x1 v env) k c1
      R.VGround (GEither R v) -> eval (def x2 v env) k c2
      v                       -> error $ "Non-either in case analysis: " ++ show v
  CCasePair _ e x1 x2 c ->
    case evalValue env e of
      R.VGround (GPair v1 v2) -> eval (def x2 v2 (def x1 v1 env)) k c
      v                       -> error $ "Non-pair in case analysis: " ++ show v
  CDo _ x c1 c2 ->
    eval env (R.FDo x c2 env : k) c1
  CEffect _ _ _ c -> eval env k c
  CAnnot _ c _ -> eval env k c
  COp _ op v ->
    dispatch [] k
    where
      dispatch inner (fr@(R.FHandle h henv) : outer)
        | Just (OpClause x r cop) <- lookup op (opClauses h) =
            let newEnv = def x (evalValue env v) $ def r (R.VCont (reverse (fr : inner))) henv
            in  eval newEnv outer cop
      dispatch inner (fr : outer) = dispatch (fr : inner) outer
      dispatch _ [] = Impure op (evalValue env v) k
  CHandle _ hv _ c ->
    case evalValue env hv of
      R.VHandlerClosure h henv -> case finClause h of
        Just (FinClause x c') ->
          eval env (R.FHandle h{ finClause = Nothing } henv : R.FDo x c' henv : k) c
        Nothing ->
          eval env (R.FHandle h henv : k) c
      v -> error $ "Non-handler in handle statement: " ++ show v

resume :: R.Cont -> R.Value -> Result
resume k v =
  case k of
    [] -> Pure v
    R.FDo x c env : k' -> eval (def x v env) k' c
    R.FHandle h henv : k' ->
      let RetClause x cr = retClause h
      in  eval (def x v henv) k' cr

evalValue :: Env -> Value -> R.Value
evalValue env = \case
  VVar _ x     -> find x env
  VGround _ g  -> R.VGround (fmap (evalValue env) g)
  VFun _ x c   -> R.VClosure x c env
  VRec _ f x c -> R.VRecClosure f x c env
  VHandler _ h -> R.VHandlerClosure h env
  VAnnot _ v _ -> evalValue env v
