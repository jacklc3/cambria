module Elaborate (elaborate) where

import Syntax.Core

import Inference.Infer (infer)
import Parsing.Parser (parse)
import Parsing.Desugar (desugar)

-- Parses, desugars and infers
elaborate :: String -> Either String (Computation' CompType, CompType)
elaborate src = parse src >>= desugar >>= infer
