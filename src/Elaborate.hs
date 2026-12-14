module Elaborate (Annotation(..), elaborate) where

import Syntax.Core

import Inference.Infer (infer)
import Parsing.Parser (parse)
import Parsing.Desugar (desugar)

-- What elaborate keeps of each node's type and effect row: the interpreter's instance keeps nothing.
class Annotation a where
  fromType :: CompType -> a

instance Annotation () where
  fromType _ = ()

instance Annotation CompType where
  fromType = id

-- Parses, desugars and infers
elaborate :: Annotation a => String -> Either String (Computation' a, CompType)
elaborate src = do
  ast <- parse src >>= desugar
  (typed, t) <- infer ast
  return (fmap fromType typed, t)
