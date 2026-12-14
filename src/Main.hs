module Main where

import Data.IORef (atomicModifyIORef', newIORef)
import Data.Maybe (fromMaybe)
import System.Environment (getArgs)
import System.Exit (exitFailure)

import Interpreter.Runtime (OpTable, interpret, opHandlers)
import Interpreter.Semantics (resume)
import Interpreter.Value
import Syntax.Core (Ground(..))

-- Draws come from the tape in order, cycling, the same way the Chez prelude reads it.
taped :: [Double] -> IO OpTable
taped []    = fail "empty random tape"
taped draws = do
  tape <- newIORef (cycle draws)
  let draw = atomicModifyIORef' tape (\(x : xs) -> (xs, x))
      replaced =
        [ ("flip",      \_                     k -> resume k . VGround . GBool . (< 0.5) <$> draw)
        , ("bernoulli", \(VGround (GDouble n)) k -> resume k . VGround . GBool . (< n)   <$> draw)
        , ("uniform",   \_                     k -> resume k . VGround . GDouble         <$> draw)
        ]
  return [ (op, fromMaybe h (lookup op replaced)) | (op, h) <- opHandlers ]

run :: OpTable -> FilePath -> IO ()
run ops filename = do
  content <- readFile filename
  result  <- interpret ops content
  case result of
    Left err  -> putStrLn err >> exitFailure
    Right out -> putStrLn out

main :: IO ()
main = do
  args <- getArgs
  case args of
    [filename] -> run opHandlers filename
    ["--random-tape", tapeFile, filename] -> do
      draws <- map read . lines <$> readFile tapeFile
      ops   <- taped draws
      run ops filename
    _ -> putStrLn "Usage: cambria [--random-tape <file>] <filename>"
