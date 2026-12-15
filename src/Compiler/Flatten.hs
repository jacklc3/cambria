{-# LANGUAGE LambdaCase #-}

-- Worker/wrapper for functions whose parameter is a tuple: when the body uses the parameter only
-- through product cases and projections, the worker takes the components as separate parameters. Both
-- are total and pure on a value of pair type, so the worker computes them once, at the call, wherever
-- the body did.
module Compiler.Flatten (Parts(..), flatten, components) where

import qualified Data.Map as Map

import Syntax.Core (Ground(..), Ident, Side(..))
import Primitives (aliases)
import Compiler.IR
import Compiler.State (freeValue)

-- How a worker receives a value: whole, or as the components of a pair.
data Parts = Whole | Split Parts Parts

data Use = Unused | Used | Projected Use Use

instance Semigroup Use where
  Unused <> u = u
  u <> Unused = u
  Projected a b <> Projected c d = Projected (a <> c) (b <> d)
  _ <> _ = Used

instance Monoid Use where
  mempty = Unused

-- The components a worker for fun x -> c takes, named after x, and the body over them.
flatten :: Ident -> Comp -> Maybe ([Ident], Parts, Comp)
flatten x c = case useOf x c of
  Projected a b ->
    let parts = Split (whole a) (whole b)
        tree = named x parts
    in  Just (leaves tree, parts, rewrite (Map.singleton x tree) c)
  _ -> Nothing
  where
    whole = \case
      Projected a b -> Split (whole a) (whole b)
      _             -> Whole

data Tree = Leaf Ident | Node Tree Tree

named :: Ident -> Parts -> Tree
named x = go ""
  where
    go path = \case
      Whole     -> Leaf (x ++ "%" ++ reverse path)
      Split a b -> Node (go ('1' : path) a) (go ('2' : path) b)

leaves :: Tree -> [Ident]
leaves = \case
  Leaf l   -> [l]
  Node a b -> leaves a ++ leaves b

-- The arguments of a call of the worker on v, when v's components can be had without evaluation.
components :: Parts -> Value -> Maybe [Either Value (Value, [Side])]
components = go []
  where
    go path parts v = case (parts, v) of
      (Whole, _)                  -> Just [if null path then Left v else Right (v, reverse path)]
      (Split a b, Lit (GPair u w)) | null path -> (++) <$> go [] a u <*> go [] b w
      (Split a b, Var _)          -> (++) <$> go (L : path) a v <*> go (R : path) b v
      _                           -> Nothing

projection :: Ident -> Maybe Side
projection p = case Map.findWithDefault p p aliases of
  "fst" -> Just L
  "snd" -> Just R
  _     -> Nothing

side :: Side -> Use -> Use
side L u = Projected u Unused
side R u = Projected Unused u

-- Used: x occurs other than as the scrutinee of a product case or the argument of a projection, or
-- inside a handler.
useOf :: Ident -> Comp -> Use
useOf x = comp
  where
    comp (Comp _ s) = case s of
      CasePair (Var z) y1 y2 c | z == x, y1 /= y2, x `notElem` [y1, y2] ->
        Projected (useOf y1 c) (useOf y2 c) <> comp c
      Do y (Comp _ (App (Prim p) (Var z))) c2 | z == x, Just d <- projection p, y /= x ->
        side d (useOf y c2) <> comp c2
      App (Prim p) (Var z) | z == x, Just d <- projection p -> side d Used
      Return v           -> value v
      Perform _ v        -> value v
      Do y c1 c2         -> comp c1 <> scoped y c2
      If v c1 c2         -> value v <> comp c1 <> comp c2
      Case v y1 c1 y2 c2 -> value v <> scoped y1 c1 <> scoped y2 c2
      CasePair v y1 y2 c -> value v <> (if x `elem` [y1, y2] then Unused else comp c)
      App f v            -> value f <> value v
      Handle h c         -> value h <> comp c
    scoped y c = if y == x then Unused else comp c
    value = \case
      Var z | z == x -> Used
      Lit g          -> foldMap value g
      Fun y c        -> scoped y c
      Rec f y c      -> if f == x then Unused else scoped y c
      v@(Handler _)  -> if x `elem` freeValue v then Used else Unused
      _              -> Unused

-- Replaces the product cases and projections of the split variables by their components. useOf has
-- checked that they occur nowhere else, and binders are unique, so nothing here rebinds them.
rewrite :: Map.Map Ident Tree -> Comp -> Comp
rewrite env (Comp d s) = case s of
  Do y (Comp _ (App (Prim p) (Var z))) c2 | Just t <- part p z -> case t of
    Leaf l -> Comp d (Do y (Comp True (Return (Var l))) (rewrite env c2))
    _      -> rewrite (Map.insert y t env) c2
  App (Prim p) (Var z) | Just (Leaf l) <- part p z -> Comp True (Return (Var l))
  CasePair (Var z) y1 y2 c | Just (Node a b) <- Map.lookup z env ->
    component y1 a (component y2 b (`rewrite` c)) env
  Return v           -> Comp d (Return (value v))
  Perform o v        -> Comp d (Perform o (value v))
  Do y c1 c2         -> Comp d (Do y (rewrite env c1) (rewrite env c2))
  If v c1 c2         -> Comp d (If (value v) (rewrite env c1) (rewrite env c2))
  Case v y1 c1 y2 c2 -> Comp d (Case (value v) y1 (rewrite env c1) y2 (rewrite env c2))
  CasePair v y1 y2 c -> Comp d (CasePair (value v) y1 y2 (rewrite env c))
  App f v            -> Comp d (App (value f) (value v))
  Handle h c         -> Comp d (Handle h (rewrite env c))
  where
    part p z = do
      dir <- projection p
      Node a b <- Map.lookup z env
      return (if dir == L then a else b)
    component y t k e = case t of
      Leaf l -> Comp d (Do y (Comp True (Return (Var l))) (k e))
      _      -> k (Map.insert y t e)
    value = \case
      Lit g     -> Lit (fmap value g)
      Fun y c   -> Fun y (rewrite env c)
      Rec f y c -> Rec f y (rewrite env c)
      v         -> v
