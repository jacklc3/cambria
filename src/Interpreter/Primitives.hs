module Interpreter.Primitives where

import qualified Data.Map as Map
import Data.Unique (hashUnique)

import Syntax.Core hiding (Value, Value'(..))
import Interpreter.Value
import qualified Syntax.Core as C
import Primitives (aliases)

implementations :: Map.Map Ident Value
implementations = Map.fromList
  [ prim "+"      $ ints $ \x y -> int (x + y)
  , prim "-"      $ ints $ \x y -> int (x - y)
  , prim "*"      $ ints $ \x y -> int (x * y)
  , prim "max"    $ ints $ \x y -> int (max x y)
  -- Forced so that division by zero fails where it is applied, as in compiled code.
  , prim "div"    $ ints $ \x y -> int $! div x y
  , prim "mod"    $ ints $ \x y -> int $! mod x y
  , prim "/"
      $ ints $ \x y -> VGround (GDouble (fromIntegral x / fromIntegral y))
  , prim "++"
      $ \(VGround (GPair (VGround (GString x)) (VGround (GString y)))) -> VGround (GString (x ++ y))
  , prim "<"      $ ints $ \x y -> bool (x < y)
  , prim ">"      $ ints $ \x y -> bool (x > y)
  , prim "<="     $ ints $ \x y -> bool (x <= y)
  , prim ">="     $ ints $ \x y -> bool (x >= y)
  , prim "&&"     $ bools $ \x y -> bool (x && y)
  , prim "||"     $ bools $ \x y -> bool (x || y)
  , prim "=="     $ \(VGround (GPair x y)) -> bool (x == y)
  , prim "/="     $ \(VGround (GPair x y)) -> bool (x /= y)
  , prim "hash"   $ \(VName a) -> VGround $ GString $ show $ hashUnique a
  , ("fst",     projection "_x" "_")
  , ("snd",     projection "_" "_x")
  , prim "insert"
      $ \(VGround (GPair (VGround (GPair k v)) (VMap m))) -> VMap ((k, v) : filter (\(k', _) -> k' /= k) m)
  , prim "remove"
      $ \(VGround (GPair k (VMap m))) -> VMap (filter (\(k', _) -> k' /= k) m)
  , prim "lookup"
      $ \(VGround (GPair k (VMap m))) -> case Prelude.lookup k m of
          Just v  -> v
          Nothing -> error $ "Key not found in map: " ++ show k
  , prim "member"
      $ \(VGround (GPair k (VMap m))) -> bool (any (\(k', _) -> k' == k) m)
  , prim "winsert"
      $ \(VGround (GPair (VGround (GPair (VName a) v)) (VWeak m))) -> VWeak (Map.insert a v m)
  , prim "wremove"
      $ \(VGround (GPair (VName a) (VWeak m))) -> VWeak (Map.delete a m)
  , prim "wlookup"
      $ \(VGround (GPair (VName a) (VWeak m))) -> case Map.lookup a m of
          Just v  -> v
          Nothing -> error $ "Entry not found in weak map: " ++ show (VName a)
  , prim "wmember"
      $ \(VGround (GPair (VName a) (VWeak m))) -> bool (Map.member a m)
  , prim "::"
      $ \(VGround (GPair x (VList xs))) -> VList (x : xs)
  , prim "null"   $ \(VList xs) -> bool (null xs)
  , prim "_uncons"
      $ \(VList xs') -> case xs' of
          []     -> VGround (GEither L (VGround GUnit))
          (x:xs) -> VGround (GEither R (VGround (GPair x (VList xs))))
  , prim "absurd"
      $ \_ -> error "absurd: applied to a value of type Void"
  , prim "_matchfail"
      $ \_ -> error "Pattern match failure: no case matched"
  , ("[]",    VList [])
  , ("empty", VMap [])
  , ("wempty", VWeak Map.empty)
  ]
  where
    int  = VGround . GInt
    bool = VGround . GBool
    ints  f (VGround (GPair (VGround (GInt x)) (VGround (GInt y))))   = f x y
    bools f (VGround (GPair (VGround (GBool x)) (VGround (GBool y)))) = f x y
    prim name f = (name, VPrim f)
    projection x1 x2 =
      VClosure "_p" (C.CCasePair () (C.VVar () "_p") x1 x2 (C.CReturn () (C.VVar () "_x"))) (Env mempty)

initialEnv :: Env
initialEnv = Env (implementations <> Map.map (implementations Map.!) aliases)
