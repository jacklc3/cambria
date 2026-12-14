{-# LANGUAGE DeriveFunctor, DeriveFoldable, DeriveTraversable, LambdaCase #-}

module Syntax (module Syntax, module Types) where

import Data.List (intercalate)

import Types

data Side  = L | R deriving Eq

data Ground r
  = GInt Integer
  | GDouble Double
  | GBool Bool
  | GString String
  | GUnit
  | GPair r r
  | GEither Side r
  deriving (Eq, Functor, Foldable, Traversable)

showGround :: (r -> String) -> Ground r -> String
showGround sh = \case
  GInt i        -> show i
  GDouble n     -> show n
  GBool b       -> show b
  GString s     -> show s
  GUnit         -> "()"
  GPair v1 v2   -> "(" ++ sh v1 ++ ", " ++ sh v2 ++ ")"
  GEither L v   -> "inl " ++ sh v
  GEither R v   -> "inr " ++ sh v

data Value
  = VGround (Ground Value)
  | VVar Ident
  | VFun Ident Computation
  | VRec Ident Ident Computation
  | VHandler Handler
  | VAnnot Value ValueType

instance Show Value where
  show (VGround g)      = showGround show g
  show (VVar v)         = v
  show (VFun x c)       = "(fun " ++ x ++ " -> " ++ show c ++ ")"
  show (VRec f x c)     = "(rec " ++ f ++ " " ++ x ++ " -> " ++ show c ++ ")"
  show (VHandler h)     = show h
  show (VAnnot v t)     = "(" ++ show v ++ " : " ++ show t ++ ")"

data Computation
  = CReturn Value
  | COp Op Value
  | CDo Ident Computation Computation
  | CIf Value Computation Computation
  | CCase Value Ident Computation Ident Computation
  | CApp Value Value
  | CHandle Value [(Ident, ValueType)] Computation
  | CEffect Op Arity Computation
  | CAnnot Computation CompType

instance Show Computation where
  show (CReturn v)    = "return " ++ show v
  show (COp op v)     = "!" ++ op ++ " " ++ show v
  show (CDo x c1 c2)  = "do " ++ x ++ " <- " ++ show c1 ++ " in " ++ show c2
  show (CIf v c1 c2)  = "if " ++ show v ++ " then " ++ show c1 ++ " else " ++ show c2
  show (CCase v x1 c1 x2 c2) =
    "case " ++ show v ++ " of { inl " ++ show x1 ++ " -> " ++ show c1 ++ ", inr "
    ++ show x2 ++ " -> " ++ show c2 ++ " }"
  show (CApp v1 v2)   = show v1 ++ " " ++ show v2
  show (CHandle h sig c) = "with " ++ showParams sig ++ show h ++ " handle " ++ show c
    where
      showParams [] = ""
      showParams ts = "[" ++ intercalate ", " (map (\(p, t) -> "$" ++ p ++ " -> " ++ show t) ts) ++ "] "
  show (CEffect op ar c) = "effect !" ++ op ++ " : " ++ show ar ++ ". " ++ show c
  show (CAnnot c t)   = "(" ++ show c ++ " : " ++ show t ++ ")"

data RetClause = RetClause Ident Computation
data OpClause = OpClause Ident Ident Computation
data FinClause = FinClause Ident Computation
data Handler = Handler {
  retClause :: RetClause,
  opClauses :: [(Op, OpClause)],
  finClause :: Maybe FinClause
}

instance Show Handler where
  show (Handler (RetClause xr cr) ocs fc) =
    let
      retStr = "return " ++ xr ++ " -> " ++ show cr
      opStrs = map (\(op, OpClause x k c) -> op ++ " " ++ x ++ " " ++ k ++ " -> " ++ show c) ocs
      finStr = case fc of
        Just (FinClause xf cf) -> ", finally " ++ xf ++ " -> " ++ show cf
        Nothing -> ""
    in
      "handler { " ++ intercalate ", " (retStr : opStrs) ++ finStr ++ " }"
