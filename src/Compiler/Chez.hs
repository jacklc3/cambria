{-# LANGUAGE LambdaCase #-}

module Compiler.Chez (findChez, preludePath, standalone, withProgram, schemeArgs) where

import Control.Exception (bracket)
import System.Directory (doesFileExist, findExecutable, getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv)
import System.IO (hClose, hPutStr, openTempFile)

import Paths_cambria (getDataFileName)

preludeFile :: FilePath
preludeFile = "runtime/chez/prelude.ss"

findChez :: IO (Maybe FilePath)
findChez = lookupEnv "CHEZ" >>= \case
  Just chez -> return (Just chez)
  Nothing   -> firstFound ["scheme", "chezscheme", "chez"]
  where
    firstFound []         = return Nothing
    firstFound (c : rest) = findExecutable c >>= maybe (firstFound rest) (return . Just)

-- CAMBRIA_PRELUDE, then the installed data file, then the source tree, for in-place runs.
preludePath :: IO FilePath
preludePath = lookupEnv "CAMBRIA_PRELUDE" >>= \case
  Just p  -> return p
  Nothing -> do
    installed <- getDataFileName preludeFile
    exists    <- doesFileExist installed
    return (if exists then installed else preludeFile)

standalone :: String -> IO String
standalone prog = do
  prelude <- preludePath >>= readFile
  return (prelude ++ "\n" ++ prog)

withProgram :: String -> (FilePath -> IO a) -> IO a
withProgram src act = do
  tmp <- getTemporaryDirectory
  bracket (openTempFile tmp "cambria.ss") (removeFile . fst) $ \(file, h) -> do
    hPutStr h src
    hClose h
    act file

schemeArgs :: FilePath -> [String] -> [String]
schemeArgs file args = "--script" : file : args
