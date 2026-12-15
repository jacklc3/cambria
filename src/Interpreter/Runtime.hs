module Interpreter.Runtime (OpTable, interpret, opHandlers) where

import Control.Exception (evaluate)
import Data.Functor (void)
import Data.Unique (newUnique)
import System.Random (randomIO)

import Interpreter.GC (collect)
import Interpreter.Semantics (Result(..), eval, resume)
import Syntax.Core hiding (Value, Value'(..))
import Interpreter.Value

import Primitives (inbuiltOps)
import Interpreter.Primitives (initialEnv)
import Elaborate (elaborate)

type OpTable = [(Op, Value -> Cont -> IO Result)]

opHandlers :: OpTable
opHandlers = [ (op, handler op) | (op, _) <- inbuiltOps ]
  where
    handler "fresh"     = \_                     k -> resume k . VName                   <$> newUnique
    handler "gc"        = \_                     k -> return (resume (collect k) (VGround GUnit))
    handler "print"     = \(VGround (GString s)) k -> resume k . const (VGround GUnit)  <$> putStrLn s
    handler "read"      = \_                     k -> resume k . VGround . GString       <$> getLine
    handler "flip"      = \_                     k -> resume k . VGround . GBool         <$> randomIO
    handler "bernoulli" = \(VGround (GDouble n)) k -> resume k . VGround . GBool . (< n) <$> randomIO
    handler "uniform"   = \_                     k -> resume k . VGround . GDouble       <$> randomIO
    handler op          = error $ "Runtime: no handler for !" ++ op

-- Handles effects at the top level with the given table
handleIO :: OpTable -> Result -> IO Result
handleIO ops r =
  case r of
    Pure v        -> return $ Pure v
    Impure op v f ->
      case lookup op ops of
        Just k  -> k v f >>= handleIO ops
        Nothing -> return $ Impure op v f

-- Elaborates, evaluates under the given operations and strictly renders "value : type".
interpret :: OpTable -> String -> IO (Either String String)
interpret ops src =
  case elaborate src of
    Left err       -> return (Left err)
    Right (ast, t) -> do
      result <- handleIO ops (eval initialEnv [] (void ast))
      let rendered = show result ++ " : " ++ show t
      Right rendered <$ evaluate (foldr seq () rendered)
