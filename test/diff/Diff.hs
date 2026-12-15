{-# LANGUAGE LambdaCase #-}

module Main where

import Control.Exception (SomeException, try)
import Control.Monad (filterM, forM, unless)
import Data.Char (ord)
import Data.Function (on)
import Data.List (groupBy, intercalate, isPrefixOf, sort)
import qualified Data.Map as Map
import Data.Unique (hashUnique, newUnique)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode(..), exitFailure, exitSuccess)
import System.FilePath ((</>), dropExtension, makeRelative, takeDirectory, takeExtension)
import System.IO (hSetEncoding, stdout, utf8)
import System.Process (env, proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import System.Timeout (timeout)

import Compiler.Chez (findChez, schemeArgs, standalone, withProgram)
import Primitives (inbuiltOps, primitives)
import Interpreter.Semantics (Result(..))
import Interpreter.Value
import Syntax.Core (Ground(..), Side(..))
import qualified Syntax.Core as Core

casesDir, examplesDir, tapeFile :: FilePath
casesDir    = "test/cases"
examplesDir = "examples"
tapeFile    = "test/random-tape.txt"

-- The benchmarks at their committed (small) sizes.
benchDirs :: [FilePath]
benchDirs = ["bench/suite", "bench/multishot"]

timeLimit :: Int
timeLimit = 300

-- Caps the interpreter's heap so a runaway programme cannot exhaust the machine.
interpreterRts :: [String]
interpreterRts = ["+RTS", "-M8g", "-RTS"]

-- Calls !gc, which compiled code does not support until weak stores are collected (spec, Deferred).
skipped :: [FilePath]
skipped =
  [ "examples/local_state_gc.cba"
  ]

-- Rejected: both sides stop at the shared front end with identical output.
data Status
  = Match
  | Rejected
  | Skipped
  | Mismatch String
  | Error String

label :: Status -> String
label = \case
  Match          -> "match"
  Rejected       -> "rejected"
  Skipped        -> "skipped"
  Mismatch _     -> "MISMATCH"
  Error _        -> "ERROR"

detail :: Status -> Maybe String
detail = \case
  Mismatch d -> Just d
  Error d    -> Just d
  _          -> Nothing

failing :: Status -> Bool
failing = \case
  Mismatch _ -> True
  Error _    -> True
  _          -> False

type Outcome = Either String (ExitCode, String, String)

-- Both executables read sources in the locale's encoding, and the cases are UTF-8.
runSide :: FilePath -> [String] -> IO Outcome
runSide exe args = do
  environment <- getEnvironment
  let locale = [ (k, v) | (k, v) <- environment, k `notElem` ["LANG", "LC_ALL", "LC_CTYPE"] ]
      p      = (proc exe args) { env = Just (("LC_ALL", "C.UTF-8") : locale) }
  r <- try (timeout (timeLimit * 1000000) (readCreateProcessWithExitCode p ""))
  return $ case r of
    Left e         -> Left (exe ++ ": " ++ show (e :: SomeException))
    Right Nothing  -> Left (exe ++ ": timed out after " ++ show timeLimit ++ "s")
    Right (Just o) -> Right o

succeeded :: ExitCode -> Bool
succeeded = (== ExitSuccess)

describe :: (ExitCode, String, String) -> String
describe (code, out, err) =
  "exit " ++ show code ++ "\n" ++ indent out ++ (if null err then "" else "\n    stderr:\n" ++ indent err)
  where indent = intercalate "\n" . map ("      " ++) . lines

-- cambria-chez exits 2 on a front-end error and 4 without Chez.
diffFile :: FilePath -> IO Status
diffFile path
  | path `elem` skipped = return Skipped
  | otherwise = do
    let tape = ["--random-tape", tapeFile, path]
    compiled <- runSide "cambria-chez" tape
    interp   <- runSide "cambria" (interpreterRts ++ tape)
    return $ case (interp, compiled) of
      (Left e, _) -> Error e
      (_, Left e) -> Error e
      (Right i@(ci, oi, _), Right c@(cc, oc, _)) -> case cc of
        ExitFailure 4 -> Error ("cambria-chez could not find Chez Scheme\n" ++ describe c)
        ExitFailure 2
          | not (succeeded ci) && oi == oc -> Rejected
          | otherwise -> Mismatch ("only the compiler's front end rejects it\n  interpreter: "
                                   ++ describe i ++ "\n  compiler: " ++ describe c)
        _
          | succeeded ci == succeeded cc && oi == oc -> Match
          | otherwise -> Mismatch ("  interpreter: " ++ describe i ++ "\n  compiler: " ++ describe c)

findCases :: FilePath -> IO [FilePath]
findCases root = do
  entries <- sort . map (root </>) <$> listDirectory root
  dirs    <- filterM doesDirectoryExist entries
  nested  <- concat <$> mapM findCases dirs
  return $ filter ((== ".cba") . takeExtension) entries ++ nested

groupName :: FilePath -> String
groupName p
  | casesDir `isPrefixOf` p = takeDirectory (makeRelative casesDir p)
  | otherwise               = takeDirectory p

testName :: FilePath -> String
testName p
  | casesDir `isPrefixOf` p = dropExtension (makeRelative casesDir p)
  | otherwise               = dropExtension p

printGroup :: [(FilePath, Status)] -> IO ()
printGroup []               = return ()
printGroup grp@((p, _) : _) = do
  putStrLn $ "── " ++ groupName p ++ " ──"
  mapM_ (\(q, s) -> do
    putStrLn $ label s ++ ": " ++ testName q
    maybe (return ()) putStrLn (detail s)) grp
  putStrLn ""

-- Builds the prelude's representation of a value, for the rendering check.
schemeValue :: Value -> String
schemeValue = \case
  VGround g -> case g of
    GInt i      -> show i
    GDouble d   -> schemeDouble d
    GBool b     -> if b then "#t" else "#f"
    GString s   -> schemeString s
    GUnit       -> "cb-unit"
    GPair a b   -> "(make-cb-pair " ++ schemeValue a ++ " " ++ schemeValue b ++ ")"
    GEither L v -> "(make-cb-inl " ++ schemeValue v ++ ")"
    GEither R v -> "(make-cb-inr " ++ schemeValue v ++ ")"
  VName a              -> "(make-cb-name " ++ show (hashUnique a) ++ ")"
  -- Inserted last to first, so the head of the association list is the newest entry.
  VMap es              -> foldr (\(k, v) m -> "(cb-map-insert " ++ schemeValue k ++ " " ++ schemeValue v ++ " " ++ m ++ ")")
                            "cb-empty-map" es
  VWeak m              -> foldr (\(k, v) w -> "(cb-weak-insert " ++ schemeValue (VName k) ++ " " ++ schemeValue v ++ " " ++ w ++ ")")
                            "cb-empty-weak" (Map.toList m)
  VList vs             -> "(make-cb-list (list " ++ unwords (map schemeValue vs) ++ "))"
  VPrim _              -> "(cb-unary (lambda (x) x))"
  VClosure {}          -> "(lambda (x) x)"
  VRecClosure {}       -> "(lambda (x) x)"
  VCont _              -> "(lambda (x) x)"
  VHandlerClosure h _  -> "(make-cb-handler " ++ schemeString (show h) ++ " #f '() #f)"

schemeDouble :: Double -> String
schemeDouble d
  | isNaN d                = "+nan.0"
  | isInfinite d && d > 0  = "+inf.0"
  | isInfinite d           = "-inf.0"
  | otherwise              = show d

schemeString :: String -> String
schemeString s = "(list->string (map integer->char '(" ++ unwords (map (show . ord) s) ++ ")))"

schemeResult :: Result -> String
schemeResult = \case
  Pure v        -> "(make-cb-pure " ++ schemeValue v ++ ")"
  Impure op v _ -> "(make-cb-impure " ++ schemeString op ++ " " ++ schemeValue v ++ ")"

renderSamples :: [Double] -> IO ([Value], [Result])
renderSamples draws = do
  a <- newUnique
  b <- newUnique
  let int     = VGround . GInt
      dbl     = VGround . GDouble
      str     = VGround . GString
      pair x y = VGround (GPair x y)
      inl     = VGround . GEither L
      inr     = VGround . GEither R
      unit    = VGround GUnit
      closure = VClosure "x" (Core.CReturn () (Core.VVar () "x")) (Env Map.empty)
      doubles =
        [ 0, -0.0, 0.1, 1, 1.5, -2.25, 0.01, 0.099, 1234567, 9999999, 1.0e7, 12345678.9
        , 0.30000000000000004, 5.0e-324, 1.7976931348623157e308, 1 / 3, 2.0e-5 / 3, 100
        , 1.0e21, 1.0e22, 1.23456789e-8, 0 / 0, 1 / 0, -1 / 0, 6.02214076e23, 4.35, 0.1 + 0.2 ]
      strings =
        [ "", "hello", "a\"b", "back\\slash", "\n\t\r\a\b\f\v", "\0", "\1234x", "\1234\&5"
        , "\SO\&H", "\SOH", "\SO", "\DEL", "caf\233", "\26085\26412", "\200", "\31", " ~", "'" ]
      values =
        [ int 0, int 42, int (-7), int (2 ^ (70 :: Int)), int (-(2 ^ (70 :: Int)))
        , VGround (GBool True), VGround (GBool False), unit ]
        ++ map dbl (doubles ++ draws)
        ++ map str strings
        ++ [ pair (int 1) (str "x"), pair (pair unit (dbl 2.5)) (inl (inr (int 3)))
           , inl (pair (int 1) (int 2)), inr (inl unit)
           , VList [], VList [int 1, int 2, int 3], VList [VList [int 1], VList []]
           , VMap [], VMap [(int 2, str "b"), (int 1, str "a")]
           , VMap [(dbl (0 / 0), int 1), (dbl (0 / 0), int 2), (VMap [(int 1, unit)], VList [])]
           , VName a, VName b, pair (VName a) (VList [VName b])
           , VWeak Map.empty, VWeak (Map.fromList [(a, int 1), (b, int 2)])
           , closure, VRecClosure "f" "x" (Core.CReturn () (Core.VVar () "x")) (Env Map.empty)
           , VPrim id, VCont [], pair closure (VPrim id)
           ]
      results =
        [ Pure (int 1), Pure (VList [str "a"]), Pure closure
        , Impure "print" (str "hi") [], Impure "flip" unit [], Impure "get" (VName a) [] ]
  return (values, results)

-- Renders sample values and every tape draw with both Show and the prelude, and compares.
renderCheck :: [Double] -> IO Status
renderCheck draws = findChez >>= \case
  Nothing   -> return (Error "Chez Scheme not found: install it or set CHEZ")
  Just chez -> do
    (values, results) <- renderSamples draws
    let shows'  = map show values ++ map show results
        prog    = unlines $
          [ "(for-each (lambda (s) (display s) (newline)) (list" ]
          ++ [ "  (cb-show " ++ schemeValue v ++ ")" | v <- values ]
          ++ [ "  (cb-show-result " ++ schemeResult r ++ ")" | r <- results ]
          ++ [ "))" ]
    program <- standalone prog
    out <- try (withProgram program $ \file -> readProcessWithExitCode chez (schemeArgs file []) "")
    return $ case out of
      Left e -> Error (show (e :: SomeException))
      Right (ExitSuccess, o, _)
        | lines o == shows' -> Match
        | otherwise -> Mismatch $ intercalate "\n"
            [ "  Haskell: " ++ h ++ "\n  Chez:    " ++ c
            | (h, c) <- zip shows' (lines o ++ repeat "<missing>"), h /= c ]
      Right r -> Error (describe r)

-- The prelude must define exactly the primitives of Primitives.primitives and the operations of inbuiltOps.
keysCheck :: IO Status
keysCheck = findChez >>= \case
  Nothing   -> return (Error "Chez Scheme not found: install it or set CHEZ")
  Just chez -> do
    program <- standalone $ unlines
      [ "(for-each (lambda (p) (display (car p)) (newline)) cb-primitives)"
      , "(display \"--\") (newline)"
      , "(for-each (lambda (p) (display (symbol->string (car p))) (newline)) cb-top-level-ops)" ]
    out <- try (withProgram program $ \file -> readProcessWithExitCode chez (schemeArgs file []) "")
    return $ case out of
      Left e -> Error (show (e :: SomeException))
      Right (ExitSuccess, o, _) ->
        let (prims, ops) = break (== "--") (lines o)
            differ name expected actual
              | sort expected == sort actual = []
              | otherwise = [ "  " ++ name ++ " only in Haskell: " ++ unwords (filter (`notElem` actual) expected)
                              ++ "\n  " ++ name ++ " only in the prelude: " ++ unwords (filter (`notElem` expected) actual) ]
        in  case differ "primitives" (Map.keys primitives) prims
                 ++ differ "operations" (map fst inbuiltOps) (drop 1 ops) of
              []    -> Match
              diffs -> Mismatch (intercalate "\n" diffs)
      Right r -> Error (describe r)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- getArgs
  mapM_ (\d -> do
    hasDir <- doesDirectoryExist d
    unless hasDir $ do
      putStrLn $ "ERROR: " ++ d ++ " not found."
      exitFailure) [casesDir, examplesDir]
  draws <- map read . lines <$> readFile tapeFile
  files <- if null args
    then concat <$> mapM findCases ([casesDir, examplesDir] ++ benchDirs)
    else return args

  render <- renderCheck draws
  keys   <- keysCheck
  putStrLn $ "── prelude ──"
  putStrLn $ label render ++ ": prelude rendering agrees with Show"
  maybe (return ()) putStrLn (detail render)
  putStrLn $ label keys ++ ": prelude defines exactly the primitives and top-level operations"
  maybe (return ()) putStrLn (detail keys)
  putStrLn ""

  results <- forM files $ \f -> (,) f <$> diffFile f
  mapM_ printGroup (groupBy ((==) `on` groupName . fst) results)

  let statuses = map snd results
      count l  = length (filter ((== l) . label) statuses)
      summary  = intercalate ", "
        [ show (count l) ++ " " ++ l
        | l <- ["match", "rejected", "skipped", "MISMATCH", "ERROR"] ]
  putStrLn $ "Differential summary (" ++ show (length results) ++ " files): " ++ summary
  putStrLn $ "Rendering check: " ++ label render ++ ", keys check: " ++ label keys
  if any failing (render : keys : statuses) then exitFailure else exitSuccess
