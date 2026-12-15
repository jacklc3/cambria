{-# LANGUAGE LambdaCase, TypeFamilies #-}

module Syntax.Core (module Syntax.Core, module Syntax.Types, module Syntax.Ground) where

import Data.List (intercalate)

import Syntax.Types
import Syntax.Ground

-- The phases of the syntax: before inference, and after with every node's type.
data Untyped
data Typed

type family VAnn p where
  VAnn Untyped = ()
  VAnn Typed   = ValueType

-- A computation's type includes its effect row.
type family CAnn p where
  CAnn Untyped = ()
  CAnn Typed   = CompType

data Value' p
  = VGround (VAnn p) (Ground (Value' p))
  | VVar (VAnn p) Ident
  | VFun (VAnn p) Ident (Computation' p)
  | VRec (VAnn p) Ident Ident (Computation' p)
  | VHandler (VAnn p) (Handler' p)
  | VAnnot (VAnn p) (Value' p) ValueType

data Computation' p
  = CReturn (CAnn p) (Value' p)
  | COp (CAnn p) Op (Value' p)
  | CDo (CAnn p) Ident (Computation' p) (Computation' p)
  | CIf (CAnn p) (Value' p) (Computation' p) (Computation' p)
  | CCase (CAnn p) (Value' p) Ident (Computation' p) Ident (Computation' p)
  | CCasePair (CAnn p) (Value' p) Ident Ident (Computation' p)
  | CApp (CAnn p) (Value' p) (Value' p)
  | CHandle (CAnn p) (Value' p) [(Ident, ValueType)] (Computation' p)
  | CEffect (CAnn p) Op Arity (Computation' p)
  | CAnnot (CAnn p) (Computation' p) CompType

data RetClause p = RetClause Ident (Computation' p)
data OpClause p = OpClause Ident Ident (Computation' p)
data FinClause p = FinClause Ident (Computation' p)
data Handler' p = Handler {
  retClause :: RetClause p,
  opClauses :: [(Op, OpClause p)],
  finClause :: Maybe (FinClause p)
}

type Value = Value' Untyped
type Computation = Computation' Untyped
type Handler = Handler' Untyped

valueAnnotation :: Value' p -> VAnn p
valueAnnotation = \case
  VGround a _   -> a
  VVar a _      -> a
  VFun a _ _    -> a
  VRec a _ _ _  -> a
  VHandler a _  -> a
  VAnnot a _ _  -> a

compAnnotation :: Computation' p -> CAnn p
compAnnotation = \case
  CReturn a _       -> a
  COp a _ _         -> a
  CDo a _ _ _       -> a
  CIf a _ _ _       -> a
  CCase a _ _ _ _ _ -> a
  CCasePair a _ _ _ _ -> a
  CApp a _ _        -> a
  CHandle a _ _ _   -> a
  CEffect a _ _ _   -> a
  CAnnot a _ _      -> a

-- Maps the annotations of every value node with fv and every computation node with fc.
reannotate :: (VAnn p -> VAnn q) -> (CAnn p -> CAnn q) -> Computation' p -> Computation' q
reannotate fv fc = comp
  where
    comp = \case
      CReturn a v           -> CReturn (fc a) (val v)
      COp a op v            -> COp (fc a) op (val v)
      CDo a x c1 c2         -> CDo (fc a) x (comp c1) (comp c2)
      CIf a v c1 c2         -> CIf (fc a) (val v) (comp c1) (comp c2)
      CCase a v x1 c1 x2 c2 -> CCase (fc a) (val v) x1 (comp c1) x2 (comp c2)
      CCasePair a v x1 x2 c -> CCasePair (fc a) (val v) x1 x2 (comp c)
      CApp a f v            -> CApp (fc a) (val f) (val v)
      CHandle a h sig c     -> CHandle (fc a) (val h) sig (comp c)
      CEffect a op ar c     -> CEffect (fc a) op ar (comp c)
      CAnnot a c t          -> CAnnot (fc a) (comp c) t
    val = \case
      VGround a g  -> VGround (fv a) (fmap val g)
      VVar a x     -> VVar (fv a) x
      VFun a x c   -> VFun (fv a) x (comp c)
      VRec a f x c -> VRec (fv a) f x (comp c)
      VHandler a h -> VHandler (fv a) (handler h)
      VAnnot a v t -> VAnnot (fv a) (val v) t
    handler (Handler (RetClause xr cr) ocs fin) =
      Handler (RetClause xr (comp cr))
              [ (op, OpClause x k (comp c)) | (op, OpClause x k c) <- ocs ]
              (fmap (\(FinClause xf cf) -> FinClause xf (comp cf)) fin)

erase :: Computation' Typed -> Computation
erase = reannotate (const ()) (const ())

instance Show (Value' p) where
  show (VGround _ g)     = showGround show g
  show (VVar _ v)        = v
  show (VFun _ x c)      = "(fun " ++ x ++ " -> " ++ show c ++ ")"
  show (VRec _ f x c)    = "(rec " ++ f ++ " " ++ x ++ " -> " ++ show c ++ ")"
  show (VHandler _ h)    = show h
  show (VAnnot _ v t)    = "(" ++ show v ++ " : " ++ show t ++ ")"

instance Show (Computation' p) where
  show (CReturn _ v)    = "return " ++ show v
  show (COp _ op v)     = "!" ++ op ++ " " ++ show v
  show (CDo _ x c1 c2)  = "do " ++ x ++ " <- " ++ show c1 ++ " in " ++ show c2
  show (CIf _ v c1 c2)  = "if " ++ show v ++ " then " ++ show c1 ++ " else " ++ show c2
  show (CCase _ v x1 c1 x2 c2) =
    "case " ++ show v ++ " of { inl " ++ x1 ++ " -> " ++ show c1 ++ ", inr "
    ++ x2 ++ " -> " ++ show c2 ++ " }"
  show (CCasePair _ v x1 x2 c) =
    "case " ++ show v ++ " of { (" ++ x1 ++ ", " ++ x2 ++ ") -> " ++ show c ++ " }"
  show (CApp _ v1 v2)   = show v1 ++ " " ++ show v2
  show (CHandle _ h sig c) = "with " ++ showParams sig ++ show h ++ " handle " ++ show c
    where
      showParams [] = ""
      showParams ts = "[" ++ intercalate ", " (map (\(p, t) -> "$" ++ p ++ " -> " ++ show t) ts) ++ "] "
  show (CEffect _ op ar c) = "effect !" ++ op ++ " : " ++ show ar ++ ". " ++ show c
  show (CAnnot _ c t)   = "(" ++ show c ++ " : " ++ show t ++ ")"

instance Show (Handler' p) where
  show (Handler (RetClause xr cr) ocs fc) =
    let
      retStr = "return " ++ xr ++ " -> " ++ show cr
      opStrs = map (\(op, OpClause x k c) -> op ++ " " ++ x ++ " " ++ k ++ " -> " ++ show c) ocs
      finStr = case fc of
        Just (FinClause xf cf) -> ", finally " ++ xf ++ " -> " ++ show cf
        Nothing -> ""
    in
      "handler { " ++ intercalate ", " (retStr : opStrs) ++ finStr ++ " }"
