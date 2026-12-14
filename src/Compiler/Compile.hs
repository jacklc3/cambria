module Compiler.Compile (CompileError(..), compile) where

import Syntax.Core (CompType)
import Elaborate (elaborate)
import Compiler.IR (fromCore)
import Compiler.CPS (program)

newtype CompileError = Rejected String

compile :: String -> Either CompileError String
compile src = do
  (ast, t) <- either (Left . Rejected) Right (elaborate src)
  return (program (fromCore ast) (show (t :: CompType)))
