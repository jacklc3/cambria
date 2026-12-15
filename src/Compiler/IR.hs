{-# LANGUAGE LambdaCase #-}

module Compiler.IR
  ( Value(..), Comp(..), Shape(..), Handler(..), OpClause(..), Resumption(..)
  , Native(..), StateClause(..), Start(..)
  , fromCore, operations
  ) where

import qualified Data.Map as Map
import qualified Data.Set as Set

import Syntax.Core
  ( Ground(..), Ident, Op, Arity(..), CompType(TComp), ValueType(..), EffectsType(..)
  , Value'(..), Computation'(..), RetClause(..), FinClause(..)
  , compAnnotation, valueAnnotation )
import qualified Syntax.Core as Core

data Value
  = Lit (Ground Value)
  | Var Ident
  | Prim Ident
  | Fun Ident Comp
  | Rec Ident Ident Comp
  | Handler Handler

-- A direct computation performs no operation, so it compiles to an expression for its value.
data Comp = Comp { isDirect :: Bool, shape :: Shape }

data Shape
  = Return Value
  | Perform Op Value
  | Do Ident Comp Comp
  | If Value Comp Comp
  | Case Value Ident Comp Ident Comp
  | CasePair Value Ident Ident Comp
  | App Value Value
  | Handle Value Comp

-- How a clause uses its continuation. Once means at most once on every path, never also counting.
data Resumption = TailResumptive | Once | Many | Escaping
  deriving Eq

-- The body of a tail-resumptive clause has its tail calls of the continuation replaced by returns.
data OpClause = OpClause
  { op         :: Op
  , arg        :: Ident
  , cont       :: Ident
  , resumption :: Resumption
  , body       :: Comp
  }

-- text is the syntactic handler's Show output, which is how the interpreter prints a handler value.
-- native is the handler with its state in a slot, for a handler written with the function carrier.
data Handler = MkHandler
  { text      :: String
  , retClause :: (Ident, Comp)
  , opClauses :: [OpClause]
  , finClause :: Maybe (Ident, Comp)
  , native    :: Maybe Native
  }

data Native = Native
  { stateRet     :: (Ident, Ident, Comp)
  , stateClauses :: [StateClause]
  , start        :: Start
  }

-- The body resumes by calling cont on a pair of the value and the new state; a tail-resumptive
-- body instead returns that pair. When the state is kept, the body is tail-resumptive, never reads
-- the state and returns only the value.
data StateClause = StateClause
  { stateOp         :: Op
  , stateArg        :: Ident
  , stateVar        :: Ident
  , stateCont       :: Ident
  , stateResumption :: Resumption
  , stateKept       :: Bool
  , stateBody       :: Comp
  }

-- Where the native form applies. Applied: at every handle, from the state its finally clause applies
-- the carrier to, then the rest of that clause. Supplied: where the handle's result is applied at once
-- to a value v, from v, or from a state computed from v (bound to the identifier) with a rest after it.
data Start
  = Applied Value (Maybe (Ident, Comp))
  | Supplied (Maybe (Ident, Value, Maybe (Ident, Comp)))

type Typed = Computation' Core.Typed

-- rows: the row variables in the types of the variables in scope. bound: the variables in scope,
-- so that a free variable is a primitive. inPure: an enclosing computation of the same body is pure.
data Scope = Scope
  { rows   :: Set.Set Ident
  , bound  :: Set.Set Ident
  , inPure :: Bool
  }

-- A row with no operations whose variable no variable in scope mentions can be taken empty, so the
-- computation performs nothing however the enclosing function is instantiated.
pureRow :: Scope -> CompType -> Bool
pureRow sc (TComp _ e) = case e of
  Closed ops -> Map.null ops
  Open ops r -> Map.null ops && not (r `Set.member` rows sc)

rowVars :: ValueType -> Set.Set Ident
rowVars = \case
  TPair a b      -> rowVars a <> rowVars b
  TEither a b    -> rowVars a <> rowVars b
  TFun a c       -> rowVars a <> compRowVars c
  THandler c1 c2 -> compRowVars c1 <> compRowVars c2
  TMap a b       -> rowVars a <> rowVars b
  TWeak a        -> rowVars a
  TList a        -> rowVars a
  _              -> mempty

compRowVars :: CompType -> Set.Set Ident
compRowVars (TComp t e) = rowVars t <> case e of
  Closed ops -> arities ops
  Open ops r -> Set.insert r (arities ops)
  where arities = foldMap (\(Arity a b) -> rowVars a <> rowVars b)

bind :: Ident -> ValueType -> Scope -> Scope
bind x t sc = sc { rows = rows sc <> rowVars t, bound = Set.insert x (bound sc) }

-- A function or clause body starts a new body: whether it is pure depends on its arguments.
enter :: Scope -> Scope
enter sc = sc { inPure = False }

-- Erases annotations, effect declarations and parameter signatures after reading purity from them.
fromCore :: Typed -> Comp
fromCore = comp (Scope mempty mempty False)

comp :: Scope -> Typed -> Comp
comp sc c = case c of
  CEffect _ _ _ c' -> comp sc c'
  CAnnot _ c' _    -> comp sc c'
  _ -> Comp (isPure || syntactic) s
  where
    isPure = (inPure sc || pureRow sc (compAnnotation c)) && not performs
    inner  = sc { inPure = isPure }
    performs = case c of
      COp {} -> True
      _       -> False
    (s, syntactic) = case c of
      CReturn _ v -> (Return (value sc v), True)
      COp _ o v   -> (Perform o (value sc v), False)
      CDo _ x c1 c2 ->
        let c1' = comp inner c1
            c2' = comp (bind x (value' c1) inner) c2
        in  (Do x c1' c2', isDirect c1' && isDirect c2')
      CIf _ v c1 c2 ->
        let c1' = comp inner c1
            c2' = comp inner c2
        in  (If (value sc v) c1' c2', isDirect c1' && isDirect c2')
      CCase _ v x1 c1 x2 c2 ->
        let (tl, tr) = case typeOf v of
              TEither a b -> (a, b)
              t           -> (t, t)
            c1' = comp (bind x1 tl inner) c1
            c2' = comp (bind x2 tr inner) c2
        in  (Case (value sc v) x1 c1' x2 c2', isDirect c1' && isDirect c2')
      CCasePair _ v x1 x2 c' ->
        let (t1, t2) = case typeOf v of
              TPair a b -> (a, b)
              t         -> (t, t)
            c'' = comp (bind x2 t2 (bind x1 t1 inner)) c'
        in  (CasePair (value sc v) x1 x2 c'', isDirect c'')
      CApp _ f v -> (App (value sc f) (value sc v), primitive f)
      CHandle _ h _ c' -> (Handle (value sc h) (comp (enter sc) c'), False)
      _ -> error "comp: effect and annotation nodes are removed above"
    value' = Core.value . compAnnotation
    primitive = \case
      VVar _ x -> not (x `Set.member` bound sc)
      _         -> False

typeOf :: Value' Core.Typed -> ValueType
typeOf = valueAnnotation

value :: Scope -> Value' Core.Typed -> Value
value sc v = case v of
  VGround _ g -> Lit (fmap (value sc) g)
  VVar _ x
    | x `Set.member` bound sc -> Var x
    | otherwise               -> Prim x
  VFun _ x c  -> Fun x (comp (bind x (argType v) (enter sc)) c)
  -- The recursive variable is left out of rows: it denotes this function, whose row is the body's.
  VRec _ f x c ->
    let sc' = bind x (argType v) (enter sc)
    in  Rec f x (comp sc' { bound = Set.insert f (bound sc') } c)
  VHandler _ h -> Handler (handler (enter sc) (typeOf v) h)
  VAnnot _ v' _ -> value sc v'
  where
    argType u = case typeOf u of
      TFun a _ -> a
      t        -> t

handler :: Scope -> ValueType -> Core.Handler' Core.Typed -> Handler
handler sc t h@(Core.Handler (RetClause xr cr) ocs fc) = MkHandler
  { text      = show h
  , retClause = (xr, comp (bind xr hIn sc) cr)
  , opClauses = [ clause o x r c | (o, Core.OpClause x r c) <- ocs ]
  , finClause = (\(FinClause xf cf) -> (xf, comp (bind xf hOut sc) cf)) <$> fc
  , native    = Nothing
  }
  where
    (hIn, ops) = case t of
      THandler (TComp a e) _ -> (a, Just (case e of Closed m -> m; Open m _ -> m))
      _                      -> (t, Nothing)
    hOut = Core.value (compAnnotation cr)
    clause o x r c =
      let resumes = TFun opRet (compAnnotation c)
          (opArg, opRet) = case Map.lookup o =<< ops of
            Just (Arity a b) -> (a, b)
            Nothing          -> (t, t)
          sc' = bind x opArg (bind r resumes sc)
          kind = resumptionOf x r c
          c' = if kind == TailResumptive then tailReturns r c else c
      in  OpClause o x r kind (comp sc' c')

-- When the argument and the continuation share a name the argument shadows it, as in the interpreter.
resumptionOf :: Ident -> Ident -> Typed -> Resumption
resumptionOf x r c
  | x == r          = Once
  | escapes r c     = Escaping
  | tailCalls r c   = TailResumptive
  | resumes r c > 1 = Many
  | otherwise       = Once

-- r is used other than as the function of a call, or inside a function or handler that may outlive the clause.
escapes :: Ident -> Typed -> Bool
escapes r = \case
  CReturn _ v           -> mentions v
  COp _ _ v             -> mentions v
  CDo _ x c1 c2         -> escapes r c1 || (x /= r && escapes r c2)
  CIf _ v c1 c2         -> mentions v || escapes r c1 || escapes r c2
  CCase _ v x1 c1 x2 c2 -> mentions v || (x1 /= r && escapes r c1) || (x2 /= r && escapes r c2)
  CCasePair _ v x1 x2 c -> mentions v || (x1 /= r && x2 /= r && escapes r c)
  CApp _ f v            -> called f || mentions v
  CHandle _ h _ c       -> mentions h || escapes r c
  CEffect _ _ _ c       -> escapes r c
  CAnnot _ c _          -> escapes r c
  where
    mentions = valueMentions r
    called = \case
      VVar _ _ -> False
      f         -> mentions f

-- The most calls of r on any path.
resumes :: Ident -> Typed -> Int
resumes r = \case
  CApp _ (VVar _ y) _ | y == r -> 1
  CDo _ x c1 c2         -> resumes r c1 + (if x == r then 0 else resumes r c2)
  CIf _ _ c1 c2         -> max (resumes r c1) (resumes r c2)
  CCase _ _ x1 c1 x2 c2 -> max (if x1 == r then 0 else resumes r c1) (if x2 == r then 0 else resumes r c2)
  CCasePair _ _ x1 x2 c -> if x1 == r || x2 == r then 0 else resumes r c
  CHandle _ _ _ c       -> resumes r c
  CEffect _ _ _ c       -> resumes r c
  CAnnot _ c _          -> resumes r c
  _                      -> 0

-- Every path ends in a call of r, and r occurs nowhere else.
tailCalls :: Ident -> Typed -> Bool
tailCalls r = \case
  CApp _ (VVar _ y) v | y == r -> not (valueMentions r v)
  CDo _ x c1 c2         -> not (compMentions r c1) && x /= r && tailCalls r c2
  CIf _ v c1 c2         -> not (valueMentions r v) && tailCalls r c1 && tailCalls r c2
  CCase _ v x1 c1 x2 c2 -> not (valueMentions r v) && x1 /= r && x2 /= r && tailCalls r c1 && tailCalls r c2
  CCasePair _ v x1 x2 c -> not (valueMentions r v) && x1 /= r && x2 /= r && tailCalls r c
  CEffect _ _ _ c       -> tailCalls r c
  CAnnot _ c _          -> tailCalls r c
  _                      -> False

tailReturns :: Ident -> Typed -> Typed
tailReturns r = \case
  CApp a (VVar _ y) v | y == r -> CReturn a v
  CDo a x c1 c2         -> CDo a x c1 (tailReturns r c2)
  CIf a v c1 c2         -> CIf a v (tailReturns r c1) (tailReturns r c2)
  CCase a v x1 c1 x2 c2 -> CCase a v x1 (tailReturns r c1) x2 (tailReturns r c2)
  CCasePair a v x1 x2 c -> CCasePair a v x1 x2 (tailReturns r c)
  CEffect a o ar c      -> CEffect a o ar (tailReturns r c)
  CAnnot a c t          -> CAnnot a (tailReturns r c) t
  c                      -> c

valueMentions :: Ident -> Value' a -> Bool
valueMentions r = \case
  VGround _ g  -> any (valueMentions r) g
  VVar _ y     -> y == r
  VFun _ x c   -> x /= r && compMentions r c
  VRec _ f x c -> f /= r && x /= r && compMentions r c
  VHandler _ (Core.Handler (RetClause xr cr) ocs fc) ->
    (xr /= r && compMentions r cr)
    || or [ x /= r && k /= r && compMentions r c | (_, Core.OpClause x k c) <- ocs ]
    || or [ xf /= r && compMentions r cf | Just (FinClause xf cf) <- [fc] ]
  VAnnot _ v _ -> valueMentions r v

compMentions :: Ident -> Computation' a -> Bool
compMentions r = \case
  CReturn _ v           -> valueMentions r v
  COp _ _ v             -> valueMentions r v
  CDo _ x c1 c2         -> compMentions r c1 || (x /= r && compMentions r c2)
  CIf _ v c1 c2         -> valueMentions r v || compMentions r c1 || compMentions r c2
  CCase _ v x1 c1 x2 c2 -> valueMentions r v || (x1 /= r && compMentions r c1) || (x2 /= r && compMentions r c2)
  CCasePair _ v x1 x2 c -> valueMentions r v || (x1 /= r && x2 /= r && compMentions r c)
  CApp _ f v            -> valueMentions r f || valueMentions r v
  CHandle _ h _ c       -> valueMentions r h || compMentions r c
  CEffect _ _ _ c       -> compMentions r c
  CAnnot _ c _          -> compMentions r c

operations :: Comp -> Set.Set Op
operations (Comp _ s) = case s of
  Return v           -> valueOps v
  Perform o v        -> Set.insert o (valueOps v)
  Do _ c1 c2         -> operations c1 <> operations c2
  If v c1 c2         -> valueOps v <> operations c1 <> operations c2
  Case v _ c1 _ c2   -> valueOps v <> operations c1 <> operations c2
  CasePair v _ _ c   -> valueOps v <> operations c
  App f v            -> valueOps f <> valueOps v
  Handle h c         -> valueOps h <> operations c
  where
    valueOps = \case
      Lit g       -> foldMap valueOps g
      Var _       -> mempty
      Prim _      -> mempty
      Fun _ c     -> operations c
      Rec _ _ c   -> operations c
      Handler h   -> Set.fromList (map op (opClauses h))
                     <> operations (snd (retClause h))
                     <> foldMap (operations . body) (opClauses h)
                     <> foldMap (operations . snd) (finClause h)
                     <> foldMap nativeOps (native h)
    nativeOps n = (let (_, _, c) = stateRet n in operations c)
                  <> foldMap (operations . stateBody) (stateClauses n)
                  <> case start n of
                       Applied v after -> valueOps v <> foldMap (operations . snd) after
                       Supplied from   -> foldMap (\(_, v, after) -> valueOps v <> foldMap (operations . snd) after) from
