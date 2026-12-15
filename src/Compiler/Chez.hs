{-# LANGUAGE LambdaCase #-}

module Compiler.Chez (findChez, preludePath, standalone, linked, withProgram, schemeArgs) where

import Control.Exception (IOException, bracket, try)
import Data.Bits (xor)
import Data.Char (ord)
import Data.Word (Word64)
import Numeric (showHex)
import System.Directory
  ( XdgDirectory(XdgCache), canonicalizePath, createDirectoryIfMissing, doesFileExist, findExecutable
  , getFileSize, getModificationTime, getTemporaryDirectory, getXdgDirectory, removeFile, renameFile )
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (hClose, hPutStr, openTempFile)
import System.Process (readProcessWithExitCode)

import Paths_cambria (getDataFileName)
import Compiler.Scheme (call, render, str)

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

-- Loads the prelude compiled by this Chez when it can be cached, which saves compiling it on every run.
linked :: FilePath -> String -> IO String
linked chez prog = do
  compiled <- try (compiledPrelude chez) :: IO (Either IOException (Maybe FilePath))
  case compiled of
    Right (Just so) -> return (render (call "load" [str so]) ++ "\n" ++ prog)
    _               -> standalone prog

-- Keyed by the prelude's text and the Chez binary, since compiled code is specific to a Chez build.
compiledPrelude :: FilePath -> IO (Maybe FilePath)
compiledPrelude chez = do
  source  <- preludePath
  text    <- readFile source
  exe     <- findExecutable chez >>= maybe (return chez) return >>= canonicalizePath
  size    <- getFileSize exe
  mtime   <- getModificationTime exe
  dir     <- getXdgDirectory XdgCache "cambria"
  let so = dir </> ("prelude-" ++ fnv (text ++ "\0" ++ exe ++ "\0" ++ show size ++ "\0" ++ show mtime) ++ ".so")
  cached <- doesFileExist so
  if cached then return (Just so) else do
    createDirectoryIfMissing True dir
    (tmp, h) <- openTempFile dir "prelude.so"
    hClose h
    let script = render (call "compile-file" [str source, str tmp])
    (code, _, _) <- readProcessWithExitCode chez ["-q"] script
    case code of
      ExitSuccess -> renameFile tmp so >> return (Just so)
      _           -> removeFile tmp >> return Nothing

fnv :: String -> String
fnv = flip showHex "" . foldl (\h c -> (h `xor` fromIntegral (ord c)) * 1099511628211) (14695981039346656037 :: Word64)

withProgram :: String -> (FilePath -> IO a) -> IO a
withProgram src act = do
  tmp <- getTemporaryDirectory
  bracket (openTempFile tmp "cambria.ss") (removeFile . fst) $ \(file, h) -> do
    hPutStr h src
    hClose h
    act file

schemeArgs :: FilePath -> [String] -> [String]
schemeArgs file args = "--script" : file : args
