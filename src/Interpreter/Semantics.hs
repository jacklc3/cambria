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
  | Impure Op R.Value R.Value

instance Show Result where
  show (Pure v)         = "Pure: " ++ show v
  show (Impure op v _)  = "Impure: !" ++ op ++ " " ++ show v

eval :: Env -> Computation -> Result
eval env = \case
  CReturn v ->
    Pure (evalValue env v)
  CApp f v ->
    apply (evalValue env f) (evalValue env v)
  CIf b c1 c2 ->
    case evalValue env b of
      R.VGround (GBool True)  -> eval env c1
      R.VGround (GBool False) -> eval env c2
      v                       -> error $ "Non-boolean in if condition: " ++ show v
  CCase e x1 c1 x2 c2 ->
    case evalValue env e of
      R.VGround (GEither L v) -> eval (def x1 v env) c1
      R.VGround (GEither R v) -> eval (def x2 v env) c2
      v                       -> error $ "Non-either in case analysis: " ++ show v
  CDo x c1 c2 ->
    case eval env c1 of
      Pure v               -> eval (def x v env) c2
      Impure op v f        -> Impure op v (composeCont f (rest c2))
    where
      rest (CApp (VVar "_c") _) = find "_c" env
      rest c                    = R.VClosure x c env
  CEffect _ _ c -> eval env c
  CAnnot c _ -> eval env c
  COp op v ->
    Impure op (evalValue env v) (R.VClosure "_y" (CReturn (VVar "_y")) env)
  CHandle hv _ c ->
    case evalValue env hv of
      R.VHandlerClosure h henv -> handle h henv env c
      v -> error $ "Non-handler in handle statement: " ++ show v

apply :: R.Value -> R.Value -> Result
apply f v =
  case f of
    R.VClosure x c cEnv ->
      let newEnv = def x v cEnv
      in  eval newEnv c
    self@(R.VRecClosure g x c cEnv) ->
      let newEnv = def x v (def g self cEnv)
      in  eval newEnv c
    R.VPrim prim -> Pure $! prim v
    _            -> error $ "Non-function in application: " ++ show f

resume :: R.Value -> R.Value -> Result
resume = apply

composeCont :: R.Value -> R.Value -> R.Value
composeCont f g =
  R.VClosure "_y" (CDo "_x" (CApp (VVar "_k") (VVar "_y")) (CApp (VVar "_c") (VVar "_x")))
    (Env (Map.fromList [("_k", f), ("_c", g)]))

handle :: Handler -> Env -> Env -> Computation -> Result
handle h henv env c =
  case finClause h of
    Just (FinClause x c') ->
      case handle h{ finClause = Nothing } henv env c of
        Pure v        -> eval (def x v henv) c'
        Impure op v f -> Impure op v (composeCont f (R.VClosure x c' henv))
    Nothing ->
      case eval env c of
        Pure v ->
          let RetClause x cr = retClause h
          in  eval (def x v henv) cr
        Impure op v f ->
          case lookup op (opClauses h) of
            Just (OpClause x k cop) ->
              let newEnv = def x v $ def k (deepHandle f) henv
              in  eval newEnv cop
            Nothing -> Impure op v (deepHandle f)
          where
            deepHandle f' =
              R.VClosure "_y" (CHandle (VVar "_h") [] (CApp (VVar "_k") (VVar "_y")))
                (Env (Map.fromList [("_h", R.VHandlerClosure h henv), ("_k", f')]))

evalValue :: Env -> Value -> R.Value
evalValue env = \case
  VVar x      -> find x env
  VGround g   -> R.VGround (fmap (evalValue env) g)
  VFun x c    -> R.VClosure x c env
  VRec f x c  -> R.VRecClosure f x c env
  VHandler h  -> R.VHandlerClosure h env
  VAnnot v _  -> evalValue env v
