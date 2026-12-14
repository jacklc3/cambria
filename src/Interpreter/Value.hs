module Interpreter.Value where

import Data.List (intercalate)
import qualified Data.Map as Map
import Data.Unique (Unique, hashUnique)

import Syntax.Core (Ground(..), Ident, Computation, Handler, showGround)

type Name  = Unique
newtype Env = Env (Map.Map Ident Value)

data Value
  = VGround (Ground Value)
  | VClosure Ident Computation Env
  | VRecClosure Ident Ident Computation Env
  | VHandlerClosure Handler Env
  | VCont Cont
  | VPrim (Value -> Value)
  | VName Name
  | VMap [(Value, Value)]
  | VWeak (Map.Map Name Value)
  | VList [Value]

data Frame
  = FDo Ident Computation Env
  | FHandle Handler Env

type Cont = [Frame]

instance Show Value where
  show (VGround g)           = showGround show g
  show (VName a)             = "<a" ++ show (hashUnique a) ++ ">"
  show (VMap entries)        = "{" ++ intercalate ", " (map (\(k,v) -> show k ++ ": " ++ show v) entries) ++ "}"
  show (VWeak m)             = "<weak:" ++ show (Map.size m) ++ ">"
  show (VList vs)            = "[" ++ intercalate ", " (map show vs) ++ "]"
  show (VPrim _)             = "<primitive>"
  show (VClosure _ _ _)      = "<closure>"
  show (VRecClosure _ _ _ _) = "<closure>"
  show (VHandlerClosure h _) = show h
  show (VCont _)             = "<closure>"

instance Eq Value where
  (VGround g1) == (VGround g2) = g1 == g2
  (VName a1) == (VName a2)     = a1 == a2
  (VMap m1) == (VMap m2)       = m1 == m2
  (VList l1) == (VList l2)     = l1 == l2
  _ == _                       = False
