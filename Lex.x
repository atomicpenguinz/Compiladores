{
module Lex where

import Token
}

%wrapper "basic"

$digit = [0-9]
$alpha = [a-zA-Z]
$alphanum = [a-zA-Z0-9_]

@double = $digit+(\.$digit+)
@int = $digit+
@id = $alpha $alphanum*

tokens :-

<0> $white+ ;
<0> "//".* ;
<0> @double {\s -> DOUBLE (read s) }
<0> @int {\s -> INT (read s) }

<0> "+"         { \s -> ADD }
<0> "-"         { \s -> SUB }
<0> "*"         { \s -> MUL }
<0> "/"         { \s -> DIV }

<0> "("         { \s -> LPAR }
<0> ")"         { \s -> RPAR }

<0> "=="        { \s -> REQ }
<0> "/="        { \s -> RDIF }
<0> "<"         { \s -> RLT }
<0> ">"         { \s -> RGT }
<0> "<="        { \s -> RLE }
<0> ">="        { \s -> RGE }

<0> "&&"        { \s -> AND }
<0> "||"        { \s -> OR  }
<0> "!"         { \s -> NOT }

<0> "int"       { \s -> INT_T }   
<0> "double"    { \s -> DOUBLE_T }      
<0> "string"    { \s -> STRING_T }       
<0> "void"      { \s -> VOID }    

<0> ","         { \s -> COMMA } 
<0> ";"         { \s -> SEMICOLON } 
<0> "{"         { \s -> LBRACE } 
<0> "}"         { \s -> RBRACE } 

<0> "if"        { \s -> IF }  
<0> "else"      { \s -> ELSE }    
<0> "while"     { \s -> WHILE }     

<0> "="         { \s -> ASSIGN } 
<0> "return"    { \s -> RETURN }      

<0> "read"      { \s -> READ }    
<0> "print"     { \s -> PRINT }     

<0> @id {\s -> ID s}
<0> \"[^\"]*\" { \s -> LSTRING (init (tail s))}
{
}
