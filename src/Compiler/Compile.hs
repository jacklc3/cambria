module Compiler.Compile (CompileError(..), compile) where

import Syntax.Core

import Elaborate (elaborate)

data CompileError
  = Rejected String
  | NotYetCompiled

compile :: String -> Either CompileError String
compile src = do
  (ast, t) <- either (Left . Rejected) Right (elaborate src)
  generate ast t

generate :: Computation -> CompType -> Either CompileError String
generate _ _ = Left NotYetCompiled
