module Parsing.Token where

data TokenKind
  = TokInt Integer
  | TokDouble Double
  | TokNegInt Integer
  | TokNegDouble Double
  | TokBool Bool
  | TokString String
  | TokIdent String
  | TokOp String
  | TokSymOp String
  -- Keywords
  | TokFun
  | TokRec
  | TokLet
  | TokInfixl
  | TokInfixr
  | TokInfix
  | TokHandler
  | TokReturn
  | TokFinally
  | TokDo
  | TokIn
  | TokIf
  | TokThen
  | TokElse
  | TokWith
  | TokHandle
  | TokFrom
  | TokInl
  | TokInr
  | TokCase
  | TokOf
  -- Type names
  | TokTUnit
  | TokTVoid
  | TokTInt
  | TokTBool
  | TokTDouble
  | TokTString
  | TokTName
  | TokTMap
  | TokTWeak
  | TokTList
  -- Symbols
  | TokUnit
  | TokArrow
  | TokLeftArrow
  | TokEquals
  | TokPlus
  | TokAsterisk
  | TokLParen
  | TokRParen
  | TokLBrace
  | TokRBrace
  | TokLBracket
  | TokRBracket
  | TokComma
  | TokExclam
  | TokUnderscore
  | TokSemiColon
  | TokEffect
  | TokSquigglyArrow
  | TokColon
  | TokDot
  | TokCons
  | TokNil
  | TokTypeParam String
  | TokEllipsis
  | TokFatArrow
