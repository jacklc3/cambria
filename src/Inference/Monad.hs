module Inference.Monad where

import Control.Monad.Except
import Control.Monad.State
import Control.Monad.Reader
import qualified Data.Map as Map

import Syntax.Types (Context, Ident, Op, Arity, ValueType(TVar), EffectsType(Open))

data InferState = InferState {
  count       :: Int,
  typeSubst   :: Map.Map Ident ValueType,
  effectSubst :: Map.Map Op EffectsType
}

data Env = Env {
  variables :: Context,
  params    :: Map.Map Ident ValueType
}

type Infer a = ReaderT Env (StateT InferState (Except String)) a

fresh :: Infer ValueType
fresh = do
  n <- gets count
  modify (\st -> st { count = succ n })
  return $ TVar $ "_t" ++ show n

freshParam :: Ident -> Infer Ident
freshParam p = do
  n <- gets count
  modify (\st -> st { count = succ n })
  return $ p ++ "#" ++ show n

freshEffects :: Map.Map Op Arity -> Infer EffectsType
freshEffects ops = do
  n <- gets count
  modify (\st -> st { count = succ n })
  return $ Open ops ("_e" ++ show n)

runInfer :: Context -> Infer a -> Either String a
runInfer ctx m = runExcept (evalStateT (runReaderT m (Env ctx mempty)) (InferState 0 mempty mempty))
