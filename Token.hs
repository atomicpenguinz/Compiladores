module Token where

data Token
  = INT Int
  | DOUBLE Double
  | ID String
  | LSTRING String

  | ADD
  | SUB
  | MUL
  | DIV

  | LPAR
  | RPAR

  | REQ
  | RDIF
  | RLT
  | RGT
  | RLE
  | RGE

  | AND
  | OR
  | NOT

  | INT_T
  | DOUBLE_T
  | STRING_T
  | VOID

  | COMMA
  | SEMICOLON 
  | LBRACE
  | RBRACE

  | IF
  | ELSE
  | WHILE

  | ASSIGN
  | RETURN

  | READ
  | PRINT

  deriving (Eq, Show)
  

