{-# LANGUAGE DeriveTraversable, LambdaCase, PatternSynonyms, ViewPatterns #-}

-- Every node of Value' a and Computation' a carries an annotation. Value, Computation and Handler are
-- the unannotated instance, with the old constructors as pattern synonyms. Value is a newtype, not a
-- synonym, so that importing Syntax.Core hiding (Value(..)) still hides them.
module Syntax.Core
  ( module Syntax.Types
  , module Syntax.Ground
  , Value'(..), Computation'(..), Handler'(..), RetClause(..), OpClause(..), FinClause(..)
  , Value(VGround, VVar, VFun, VRec, VHandler, VAnnot), Computation, Handler
  , pattern CReturn, pattern COp, pattern CDo, pattern CIf, pattern CCase, pattern CApp
  , pattern CHandle, pattern CEffect, pattern CAnnot
  , valueAnnotation, compAnnotation
  ) where

import Data.Coerce (coerce)
import Data.List (intercalate)

import Syntax.Types
import Syntax.Ground

data Value' a
  = VGround' a (Ground (Value' a))
  | VVar' a Ident
  | VFun' a Ident (Computation' a)
  | VRec' a Ident Ident (Computation' a)
  | VHandler' a (Handler' a)
  | VAnnot' a (Value' a) ValueType
  deriving (Functor, Foldable, Traversable)

data Computation' a
  = CReturn' a (Value' a)
  | COp' a Op (Value' a)
  | CDo' a Ident (Computation' a) (Computation' a)
  | CIf' a (Value' a) (Computation' a) (Computation' a)
  | CCase' a (Value' a) Ident (Computation' a) Ident (Computation' a)
  | CApp' a (Value' a) (Value' a)
  | CHandle' a (Value' a) [(Ident, ValueType)] (Computation' a)
  | CEffect' a Op Arity (Computation' a)
  | CAnnot' a (Computation' a) CompType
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

newtype Value = Value (Value' ())
type Computation = Computation' ()
type Handler = Handler' ()

valueAnnotation :: Value' a -> a
valueAnnotation = \case
  VGround' a _   -> a
  VVar' a _      -> a
  VFun' a _ _    -> a
  VRec' a _ _ _  -> a
  VHandler' a _  -> a
  VAnnot' a _ _  -> a

compAnnotation :: Computation' a -> a
compAnnotation = \case
  CReturn' a _       -> a
  COp' a _ _         -> a
  CDo' a _ _ _       -> a
  CIf' a _ _ _       -> a
  CCase' a _ _ _ _ _ -> a
  CApp' a _ _        -> a
  CHandle' a _ _ _   -> a
  CEffect' a _ _ _   -> a
  CAnnot' a _ _      -> a

pattern VGround :: Ground Value -> Value
pattern VGround g <- Value (VGround' _ (coerce -> g))
  where VGround g = Value (VGround' () (coerce g))

pattern VVar :: Ident -> Value
pattern VVar x <- Value (VVar' _ x)
  where VVar x = Value (VVar' () x)

pattern VFun :: Ident -> Computation -> Value
pattern VFun x c <- Value (VFun' _ x c)
  where VFun x c = Value (VFun' () x c)

pattern VRec :: Ident -> Ident -> Computation -> Value
pattern VRec f x c <- Value (VRec' _ f x c)
  where VRec f x c = Value (VRec' () f x c)

pattern VHandler :: Handler -> Value
pattern VHandler h <- Value (VHandler' _ h)
  where VHandler h = Value (VHandler' () h)

pattern VAnnot :: Value -> ValueType -> Value
pattern VAnnot v t <- Value (VAnnot' _ (Value -> v) t)
  where VAnnot (Value v) t = Value (VAnnot' () v t)

{-# COMPLETE VGround, VVar, VFun, VRec, VHandler, VAnnot #-}
{-# INLINE VGround #-}
{-# INLINE VVar #-}
{-# INLINE VFun #-}
{-# INLINE VRec #-}
{-# INLINE VHandler #-}
{-# INLINE VAnnot #-}

pattern CReturn :: Value -> Computation
pattern CReturn v <- CReturn' _ (Value -> v)
  where CReturn (Value v) = CReturn' () v

pattern COp :: Op -> Value -> Computation
pattern COp op v <- COp' _ op (Value -> v)
  where COp op (Value v) = COp' () op v

pattern CDo :: Ident -> Computation -> Computation -> Computation
pattern CDo x c1 c2 <- CDo' _ x c1 c2
  where CDo x c1 c2 = CDo' () x c1 c2

pattern CIf :: Value -> Computation -> Computation -> Computation
pattern CIf v c1 c2 <- CIf' _ (Value -> v) c1 c2
  where CIf (Value v) c1 c2 = CIf' () v c1 c2

pattern CCase :: Value -> Ident -> Computation -> Ident -> Computation -> Computation
pattern CCase v x1 c1 x2 c2 <- CCase' _ (Value -> v) x1 c1 x2 c2
  where CCase (Value v) x1 c1 x2 c2 = CCase' () v x1 c1 x2 c2

pattern CApp :: Value -> Value -> Computation
pattern CApp f v <- CApp' _ (Value -> f) (Value -> v)
  where CApp (Value f) (Value v) = CApp' () f v

pattern CHandle :: Value -> [(Ident, ValueType)] -> Computation -> Computation
pattern CHandle h sig c <- CHandle' _ (Value -> h) sig c
  where CHandle (Value h) sig c = CHandle' () h sig c

pattern CEffect :: Op -> Arity -> Computation -> Computation
pattern CEffect op ar c <- CEffect' _ op ar c
  where CEffect op ar c = CEffect' () op ar c

pattern CAnnot :: Computation -> CompType -> Computation
pattern CAnnot c t <- CAnnot' _ c t
  where CAnnot c t = CAnnot' () c t

{-# COMPLETE CReturn, COp, CDo, CIf, CCase, CApp, CHandle, CEffect, CAnnot #-}
{-# INLINE CReturn #-}
{-# INLINE COp #-}
{-# INLINE CDo #-}
{-# INLINE CIf #-}
{-# INLINE CCase #-}
{-# INLINE CApp #-}
{-# INLINE CHandle #-}
{-# INLINE CEffect #-}
{-# INLINE CAnnot #-}

instance Show (Value' a) where
  show (VGround' _ g)     = showGround show g
  show (VVar' _ v)        = v
  show (VFun' _ x c)      = "(fun " ++ x ++ " -> " ++ show c ++ ")"
  show (VRec' _ f x c)    = "(rec " ++ f ++ " " ++ x ++ " -> " ++ show c ++ ")"
  show (VHandler' _ h)    = show h
  show (VAnnot' _ v t)    = "(" ++ show v ++ " : " ++ show t ++ ")"

instance Show Value where
  show (Value v) = show v

instance Show (Computation' a) where
  show (CReturn' _ v)    = "return " ++ show v
  show (COp' _ op v)     = "!" ++ op ++ " " ++ show v
  show (CDo' _ x c1 c2)  = "do " ++ x ++ " <- " ++ show c1 ++ " in " ++ show c2
  show (CIf' _ v c1 c2)  = "if " ++ show v ++ " then " ++ show c1 ++ " else " ++ show c2
  show (CCase' _ v x1 c1 x2 c2) =
    "case " ++ show v ++ " of { inl " ++ show x1 ++ " -> " ++ show c1 ++ ", inr "
    ++ show x2 ++ " -> " ++ show c2 ++ " }"
  show (CApp' _ v1 v2)   = show v1 ++ " " ++ show v2
  show (CHandle' _ h sig c) = "with " ++ showParams sig ++ show h ++ " handle " ++ show c
    where
      showParams [] = ""
      showParams ts = "[" ++ intercalate ", " (map (\(p, t) -> "$" ++ p ++ " -> " ++ show t) ts) ++ "] "
  show (CEffect' _ op ar c) = "effect !" ++ op ++ " : " ++ show ar ++ ". " ++ show c
  show (CAnnot' _ c t)   = "(" ++ show c ++ " : " ++ show t ++ ")"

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
