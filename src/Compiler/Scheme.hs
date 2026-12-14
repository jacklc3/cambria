{-# LANGUAGE LambdaCase #-}

module Compiler.Scheme (SExpr(..), var, sym, str, call, lambda, let1, render) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord)
import Numeric (showHex)

data SExpr
  = Atom String
  | Str String
  | List [SExpr]

-- Cambria identifiers become v_-prefixed Scheme identifiers: _ doubles and any other non-alphanumeric
-- character becomes _<hex>_, so the mapping is injective and never meets a prelude or Scheme name.
var :: String -> SExpr
var x = Atom ("v_" ++ concatMap enc x)
  where
    enc c
      | isAsciiLower c || isAsciiUpper c || isDigit c = [c]
      | c == '_'  = "__"
      | otherwise = "_" ++ showHex (ord c) "_"

sym :: String -> SExpr
sym s = List [Atom "quote", Atom ("|" ++ concatMap esc s ++ "|")]
  where
    esc c | c `elem` "|\\" = ['\\', c]
          | otherwise      = [c]

str :: String -> SExpr
str = Str

call :: String -> [SExpr] -> SExpr
call f args = List (Atom f : args)

lambda :: [SExpr] -> SExpr -> SExpr
lambda params body = List [Atom "lambda", List params, body]

let1 :: [(SExpr, SExpr)] -> SExpr -> SExpr
let1 binds body = List [Atom "let", List [ List [x, e] | (x, e) <- binds ], body]

render :: SExpr -> String
render e = go e ""
  where
    go = \case
      Atom a  -> showString a
      Str s   -> showChar '"' . foldr ((.) . escape) id s . showChar '"'
      List [] -> showString "()"
      List (x : xs) -> showChar '(' . go x . foldr (\y r -> showChar ' ' . go y . r) id xs . showChar ')'
    escape c
      | c == '"' || c == '\\'          = showChar '\\' . showChar c
      | ord c >= 32 && ord c < 127     = showChar c
      | otherwise                      = showString "\\x" . showHex (ord c) . showChar ';'
