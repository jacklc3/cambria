module Main where

import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hPutStrLn, stderr)
import System.Process (rawSystem)

import Compiler.Chez (findChez, schemeArgs, standalone, withProgram)
import Compiler.Compile (CompileError(..), compile)

data Options = Options
  { emitTo     :: Maybe FilePath
  , randomTape :: Maybe FilePath
  , source     :: FilePath
  }

parseOptions :: [String] -> Maybe Options
parseOptions = go (Options Nothing Nothing "")
  where
    go o ("--emit" : f : rest)        = go o { emitTo = Just f } rest
    go o ("--random-tape" : f : rest) = go o { randomTape = Just f } rest
    go o [f]                          = Just o { source = f }
    go _ _                            = Nothing

usage :: String
usage = "Usage: cambria-chez [--emit <file.ss>] [--random-tape <file>] <filename>"

failWith :: Int -> String -> IO a
failWith code msg = hPutStrLn stderr msg >> exitWith (ExitFailure code)

main :: IO ()
main = do
  args <- getArgs
  case parseOptions args of
    Nothing -> putStrLn usage
    Just o  -> do
      content <- readFile (source o)
      case compile content of
        Left (Rejected err) -> putStrLn err >> exitWith (ExitFailure 2)  -- cambria-diff relies on exit codes 2, 3 and 4
        Left NotYetCompiled -> failWith 3 "not yet compiled"
        Right prog          -> do
          program <- standalone prog
          case emitTo o of
            Just out -> writeFile out program
            Nothing  -> do
              chez <- findChez
              case chez of
                Nothing -> failWith 4 "Chez Scheme not found: install it or set CHEZ"
                Just exe -> do
                  let tape = maybe [] (\f -> ["--random-tape", f]) (randomTape o)
                  code <- withProgram program $ \file -> rawSystem exe (schemeArgs file tape)
                  exitWith code
