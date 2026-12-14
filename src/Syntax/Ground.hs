{-# LANGUAGE DeriveFunctor, DeriveFoldable, DeriveTraversable, LambdaCase #-}

module Syntax.Ground where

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
