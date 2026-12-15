module Primitives where

import qualified Data.Map as Map
import qualified Data.Set as Set

import Syntax.Core

primitives :: Map.Map Ident Scheme
primitives = Map.fromList
  [ prim "+"      []        (TPair TInt TInt)   TInt
  , prim "-"      []        (TPair TInt TInt)   TInt
  , prim "*"      []        (TPair TInt TInt)   TInt
  , prim "max"    []        (TPair TInt TInt)   TInt
  , prim "div"    []        (TPair TInt TInt)   TInt
  , prim "mod"    []        (TPair TInt TInt)   TInt
  , prim "/"      []        (TPair TInt TInt)   TDouble
  , prim "++"     []        (TPair TString TString) TString
  , prim "<"      []        (TPair TInt TInt)   TBool
  , prim ">"      []        (TPair TInt TInt)   TBool
  , prim "<="     []        (TPair TInt TInt)   TBool
  , prim ">="     []        (TPair TInt TInt)   TBool
  , prim "&&"     []        (TPair TBool TBool) TBool
  , prim "||"     []        (TPair TBool TBool) TBool
  , prim "=="     ["a"]     (TPair ta ta)       TBool
  , prim "/="     ["a"]     (TPair ta ta)       TBool
  , prim "hash"   []        TName               TString
  , prim "fst"    ["a","b"] (TPair ta tb)       ta
  , prim "snd"    ["a","b"] (TPair ta tb)       tb
  , prim "insert" ["k","v"] (TPair (TPair tk tv) (TMap tk tv)) (TMap tk tv)
  , prim "remove" ["k","v"] (TPair tk (TMap tk tv)) (TMap tk tv)
  , prim "lookup" ["k","v"] (TPair tk (TMap tk tv)) tv
  , prim "member" ["k","v"] (TPair tk (TMap tk tv)) TBool
  , prim "winsert" ["v"]    (TPair (TPair TName tv) (TWeak tv)) (TWeak tv)
  , prim "wremove" ["v"]    (TPair TName (TWeak tv)) (TWeak tv)
  , prim "wlookup" ["v"]    (TPair TName (TWeak tv)) tv
  , prim "wmember" ["v"]    (TPair TName (TWeak tv)) TBool
  , prim "::"     ["a"]     (TPair ta (TList ta)) (TList ta)
  , prim "null"   ["a"]     (TList ta)          TBool
  , prim "_uncons" ["a"]    (TList ta) (TEither TUnit (TPair ta (TList ta)))
  , prim "absurd" ["a"]     TVoid               ta
  , prim "_matchfail" ["a"] TUnit               ta
  , ("[]",    Forall (Set.singleton "a") mempty (TList ta))
  , ("empty", Forall (Set.fromList ["k","v"]) mempty (TMap tk tv))
  , ("wempty", Forall (Set.singleton "v") mempty (TWeak tv))
  ]
  where
    ta = TVar "a"
    tb = TVar "b"
    tk = TVar "k"
    tv = TVar "v"
    prim name vs t1 t2 = (name, mkPrimScheme vs t1 t2)

mkPrimScheme :: [Ident] -> ValueType -> ValueType -> Scheme
mkPrimScheme vs t1 t2 =
  Forall (Set.fromList vs) (Set.singleton "e") (TFun t1 (TComp t2 (Open mempty "e")))

-- the desugarer emits these; a leading underscore is unbindable in the surface
aliases :: Map.Map Ident Ident
aliases = Map.fromList
  [ ("_fst",    "fst")
  , ("_snd",    "snd")
  , ("_eq",     "==")
  ]

inbuiltOps :: [(Op, Arity)]
inbuiltOps =
  [ ("fresh",     Arity TUnit TName)
  , ("gc",        Arity TUnit TUnit)
  , ("print",     Arity TString TUnit)
  , ("read",      Arity TUnit TString)
  , ("flip",      Arity TUnit TBool)
  , ("bernoulli", Arity TDouble TBool)
  , ("uniform",   Arity TUnit TDouble)
  ]

initialCtx :: Context
initialCtx = primitives <> Map.map (primitives Map.!) aliases
