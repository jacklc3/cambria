{-# LANGUAGE DeriveTraversable, LambdaCase #-}

-- Every node carries an annotation: () before inference, its type and effect row after.
module Syntax.Core (module Syntax.Core, module Syntax.Types, module Syntax.Ground) where

import Data.List (intercalate)

import Syntax.Types
import Syntax.Ground

data Value' a
  = VGround a (Ground (Value' a))
  | VVar a Ident
  | VFun a Ident (Computation' a)
  | VRec a Ident Ident (Computation' a)
  | VHandler a (Handler' a)
  | VAnnot a (Value' a) ValueType
  deriving (Functor, Foldable, Traversable)

data Computation' a
  = CReturn a (Value' a)
  | COp a Op (Value' a)
  | CDo a Ident (Computation' a) (Computation' a)
  | CIf a (Value' a) (Computation' a) (Computation' a)
  | CCase a (Value' a) Ident (Computation' a) Ident (Computation' a)
  | CApp a (Value' a) (Value' a)
  | CHandle a (Value' a) [(Ident, ValueType)] (Computation' a)
  | CEffect a Op Arity (Computation' a)
  | CAnnot a (Computation' a) CompType
  deriving (Functor, Foldable, Traversable)

data RetClause a = RetClause Ident (Computation' a)
  deriving (Functor, Foldable, Traversable)
data OpClause a = OpClause Ident Ident (Computation' a)
  deriving (Functor, Foldable, Traversable)
data FinClause a = FinClause Ident (Computation' a)
  deriving (Functor, Foldable, Traversable)
data Handler' a = Handler {
  retClause :: RetClause a,
  opClauses :: [(Op, OpClause a)],
  finClause :: Maybe (FinClause a)
} deriving (Functor, Foldable, Traversable)

type Value = Value' ()
type Computation = Computation' ()
type Handler = Handler' ()

valueAnnotation :: Value' a -> a
valueAnnotation = \case
  VGround a _   -> a
  VVar a _      -> a
  VFun a _ _    -> a
  VRec a _ _ _  -> a
  VHandler a _  -> a
  VAnnot a _ _  -> a

compAnnotation :: Computation' a -> a
compAnnotation = \case
  CReturn a _       -> a
  COp a _ _         -> a
  CDo a _ _ _       -> a
  CIf a _ _ _       -> a
  CCase a _ _ _ _ _ -> a
  CApp a _ _        -> a
  CHandle a _ _ _   -> a
  CEffect a _ _ _   -> a
  CAnnot a _ _      -> a

instance Show (Value' a) where
  show (VGround _ g)     = showGround show g
  show (VVar _ v)        = v
  show (VFun _ x c)      = "(fun " ++ x ++ " -> " ++ show c ++ ")"
  show (VRec _ f x c)    = "(rec " ++ f ++ " " ++ x ++ " -> " ++ show c ++ ")"
  show (VHandler _ h)    = show h
  show (VAnnot _ v t)    = "(" ++ show v ++ " : " ++ show t ++ ")"

instance Show (Computation' a) where
  show (CReturn _ v)    = "return " ++ show v
  show (COp _ op v)     = "!" ++ op ++ " " ++ show v
  show (CDo _ x c1 c2)  = "do " ++ x ++ " <- " ++ show c1 ++ " in " ++ show c2
  show (CIf _ v c1 c2)  = "if " ++ show v ++ " then " ++ show c1 ++ " else " ++ show c2
  show (CCase _ v x1 c1 x2 c2) =
    "case " ++ show v ++ " of { inl " ++ show x1 ++ " -> " ++ show c1 ++ ", inr "
    ++ show x2 ++ " -> " ++ show c2 ++ " }"
  show (CApp _ v1 v2)   = show v1 ++ " " ++ show v2
  show (CHandle _ h sig c) = "with " ++ showParams sig ++ show h ++ " handle " ++ show c
    where
      showParams [] = ""
      showParams ts = "[" ++ intercalate ", " (map (\(p, t) -> "$" ++ p ++ " -> " ++ show t) ts) ++ "] "
  show (CEffect _ op ar c) = "effect !" ++ op ++ " : " ++ show ar ++ ". " ++ show c
  show (CAnnot _ c t)   = "(" ++ show c ++ " : " ++ show t ++ ")"

instance Show (Handler' a) where
  show (Handler (RetClause xr cr) ocs fc) =
    let
      retStr = "return " ++ xr ++ " -> " ++ show cr
      opStrs = map (\(op, OpClause x k c) -> op ++ " " ++ x ++ " " ++ k ++ " -> " ++ show c) ocs
      finStr = case fc of
        Just (FinClause xf cf) -> ", finally " ++ xf ++ " -> " ++ show cf
        Nothing -> ""
    in
      "handler { " ++ intercalate ", " (retStr : opStrs) ++ finStr ++ " }"
