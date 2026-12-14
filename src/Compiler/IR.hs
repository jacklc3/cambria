{-# LANGUAGE LambdaCase #-}

module Compiler.IR (Value(..), Comp(..), Handler(..), OpClause(..), fromCore) where

import Syntax.Core (Ground, Ident, Op)
import qualified Syntax.Core as Core

data Value
  = Lit (Ground Value)
  | Var Ident
  | Fun Ident Comp
  | Rec Ident Ident Comp
  | Handler Handler

data Comp
  = Return Value
  | Perform Op Value
  | Do Ident Comp Comp
  | If Value Comp Comp
  | Case Value Ident Comp Ident Comp
  | App Value Value
  | Handle Value Comp

data OpClause = OpClause Op Ident Ident Comp

-- text is the syntactic handler's Show output, which is how the interpreter prints a handler value.
data Handler = MkHandler
  { text      :: String
  , retClause :: (Ident, Comp)
  , opClauses :: [OpClause]
  , finClause :: Maybe (Ident, Comp)
  }

-- Erases annotations, effect declarations and parameter signatures, none of which matter at run time.
fromCore :: Core.Computation -> Comp
fromCore = \case
  Core.CReturn v           -> Return (value v)
  Core.COp op v            -> Perform op (value v)
  Core.CDo x c1 c2         -> Do x (fromCore c1) (fromCore c2)
  Core.CIf v c1 c2         -> If (value v) (fromCore c1) (fromCore c2)
  Core.CCase v x1 c1 x2 c2 -> Case (value v) x1 (fromCore c1) x2 (fromCore c2)
  Core.CApp f v            -> App (value f) (value v)
  Core.CHandle h _ c       -> Handle (value h) (fromCore c)
  Core.CEffect _ _ c       -> fromCore c
  Core.CAnnot c _          -> fromCore c

value :: Core.Value -> Value
value = \case
  Core.VGround g   -> Lit (fmap value g)
  Core.VVar x      -> Var x
  Core.VFun x c    -> Fun x (fromCore c)
  Core.VRec f x c  -> Rec f x (fromCore c)
  Core.VHandler h  -> Handler (handler h)
  Core.VAnnot v _  -> value v

handler :: Core.Handler -> Handler
handler h@(Core.Handler (Core.RetClause xr cr) ocs fc) = MkHandler
  { text      = show h
  , retClause = (xr, fromCore cr)
  , opClauses = [ OpClause op x r (fromCore c) | (op, Core.OpClause x r c) <- ocs ]
  , finClause = (\(Core.FinClause xf cf) -> (xf, fromCore cf)) <$> fc
  }
