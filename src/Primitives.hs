module Primitives where

import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Unique (hashUnique)

import Syntax hiding (Value(..))
import Runtime.Value

data Primitive = Primitive {
  primScheme :: Scheme,
  primValue  :: Value
}

primitives :: Map.Map Ident Primitive
primitives = Map.fromList
  [ prim "+"      []        (TPair TInt TInt)   TInt    $ ints $ \x y -> int (x + y)
  , prim "-"      []        (TPair TInt TInt)   TInt    $ ints $ \x y -> int (x - y)
  , prim "*"      []        (TPair TInt TInt)   TInt    $ ints $ \x y -> int (x * y)
  , prim "max"    []        (TPair TInt TInt)   TInt    $ ints $ \x y -> int (max x y)
  , prim "/"      []        (TPair TInt TInt)   TDouble
      $ ints $ \x y -> VGround (GDouble (fromIntegral x / fromIntegral y))
  , prim "++"     []        (TPair TString TString) TString
      $ \(VGround (GPair (VGround (GString x)) (VGround (GString y)))) -> VGround (GString (x ++ y))
  , prim "<"      []        (TPair TInt TInt)   TBool   $ ints $ \x y -> bool (x < y)
  , prim ">"      []        (TPair TInt TInt)   TBool   $ ints $ \x y -> bool (x > y)
  , prim "<="     []        (TPair TInt TInt)   TBool   $ ints $ \x y -> bool (x <= y)
  , prim ">="     []        (TPair TInt TInt)   TBool   $ ints $ \x y -> bool (x >= y)
  , prim "&&"     []        (TPair TBool TBool) TBool   $ bools $ \x y -> bool (x && y)
  , prim "||"     []        (TPair TBool TBool) TBool   $ bools $ \x y -> bool (x || y)
  , prim "=="     ["a"]     (TPair ta ta)       TBool   $ \(VGround (GPair x y)) -> bool (x == y)
  , prim "/="     ["a"]     (TPair ta ta)       TBool   $ \(VGround (GPair x y)) -> bool (x /= y)
  , prim "hash"   []        TName               TString $ \(VName a) -> VGround $ GString $ show $ hashUnique a
  , prim "fst"    ["a","b"] (TPair ta tb)       ta      $ \(VGround (GPair x _)) -> x
  , prim "snd"    ["a","b"] (TPair ta tb)       tb      $ \(VGround (GPair _ x)) -> x
  , prim "insert" ["k","v"] (TPair (TPair tk tv) (TMap tk tv)) (TMap tk tv)
      $ \(VGround (GPair (VGround (GPair k v)) (VMap m))) -> VMap ((k, v) : filter (\(k', _) -> k' /= k) m)
  , prim "remove" ["k","v"] (TPair tk (TMap tk tv)) (TMap tk tv)
      $ \(VGround (GPair k (VMap m))) -> VMap (filter (\(k', _) -> k' /= k) m)
  , prim "lookup" ["k","v"] (TPair tk (TMap tk tv)) tv
      $ \(VGround (GPair k (VMap m))) -> case Prelude.lookup k m of
          Just v  -> v
          Nothing -> error $ "Key not found in map: " ++ show k
  , prim "member" ["k","v"] (TPair tk (TMap tk tv)) TBool
      $ \(VGround (GPair k (VMap m))) -> bool (any (\(k', _) -> k' == k) m)
  , prim "winsert" ["v"]    (TPair (TPair TName tv) (TWeak tv)) (TWeak tv)
      $ \(VGround (GPair (VGround (GPair (VName a) v)) (VWeak m))) -> VWeak (Map.insert a v m)
  , prim "wremove" ["v"]    (TPair TName (TWeak tv)) (TWeak tv)
      $ \(VGround (GPair (VName a) (VWeak m))) -> VWeak (Map.delete a m)
  , prim "wlookup" ["v"]    (TPair TName (TWeak tv)) tv
      $ \(VGround (GPair (VName a) (VWeak m))) -> case Map.lookup a m of
          Just v  -> v
          Nothing -> error $ "Entry not found in weak map: " ++ show (VName a)
  , prim "wmember" ["v"]    (TPair TName (TWeak tv)) TBool
      $ \(VGround (GPair (VName a) (VWeak m))) -> bool (Map.member a m)
  , prim "::"     ["a"]     (TPair ta (TList ta)) (TList ta)
      $ \(VGround (GPair x (VList xs))) -> VList (x : xs)
  , prim "null"   ["a"]     (TList ta)          TBool   $ \(VList xs) -> bool (null xs)
  , prim "_uncons" ["a"]    (TList ta) (TEither TUnit (TPair ta (TList ta)))
      $ \(VList xs') -> case xs' of
          []     -> VGround (GEither L (VGround GUnit))
          (x:xs) -> VGround (GEither R (VGround (GPair x (VList xs))))
  , prim "absurd" ["a"]     TVoid               ta
      $ \_ -> error "absurd: applied to a value of type Void"
  , prim "_matchfail" ["a"] TUnit               ta
      $ \_ -> error "Pattern match failure: no case matched"
  , ("[]",    Primitive (Forall (Set.singleton "a") mempty (TList ta))        (VList []))
  , ("empty", Primitive (Forall (Set.fromList ["k","v"]) mempty (TMap tk tv)) (VMap []))
  , ("wempty", Primitive (Forall (Set.singleton "v") mempty (TWeak tv))      (VWeak Map.empty))
  ]
  where
    ta = TVar "a"
    tb = TVar "b"
    tk = TVar "k"
    tv = TVar "v"
    int  = VGround . GInt
    bool = VGround . GBool
    ints  f (VGround (GPair (VGround (GInt x)) (VGround (GInt y))))   = f x y
    bools f (VGround (GPair (VGround (GBool x)) (VGround (GBool y)))) = f x y
    prim name vs t1 t2 f =
      (name, Primitive (mkPrimScheme vs t1 t2) (VPrim f))

mkPrimScheme :: [Ident] -> ValueType -> ValueType -> Scheme
mkPrimScheme vs t1 t2 =
  Forall (Set.fromList vs) (Set.singleton "e") (TFun t1 (TComp t2 (Open mempty "e")))

-- the desugarer emits these; a leading underscore is unbindable in the surface
aliases :: Map.Map Ident Primitive
aliases = Map.fromList
  [ ("_fst",    primitives Map.! "fst")
  , ("_snd",    primitives Map.! "snd")
  , ("_eq",     primitives Map.! "==")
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

initialEnv :: Env
initialEnv = Env (Map.map primValue (primitives <> aliases))

initialCtx :: Context
initialCtx = Map.map primScheme (primitives <> aliases)
