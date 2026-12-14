module Runtime (OpTable, runIO, opHandlers, compile) where

import Control.Exception (evaluate)
import Data.Unique (newUnique)
import System.Random (randomIO)

import GC (collect)
import Semantics (Result(..), eval, resume)
import Syntax hiding (Value(..))
import Runtime.Value

import Primitives (initialEnv, inbuiltOps)
import Inference.Infer (infer)
import Parsing.Parser (parse)
import Parsing.Desugar (desugar)

type OpTable = [(Op, Value -> Value -> IO Result)]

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

-- Parses, desugars and infers
compile :: String -> Either String (Computation, CompType)
compile src = do
  ast <- parse src >>= desugar
  t <- infer ast
  return (ast, t)

-- Handles effects at the top level with the given table
handleIO :: OpTable -> Result -> IO Result
handleIO ops r =
  case r of
    Pure v        -> return $ Pure v
    Impure op v f ->
      case lookup op ops of
        Just k  -> k v f >>= handleIO ops
        Nothing -> return $ Impure op v f

-- Compiles, evaluates under the given operations and strictly renders "value : type".
runIO :: OpTable -> String -> IO (Either String String)
runIO ops src =
  case compile src of
    Left err       -> return (Left err)
    Right (ast, t) -> do
      result <- handleIO ops (eval initialEnv ast)
      let rendered = show result ++ " : " ++ show t
      Right rendered <$ evaluate (foldr seq () rendered)
