{
module Parser where
import Token
import AST
import qualified Lex as L
}

%name calcExpr Expr
%name calcRExpr RExpr
%name calcLExpr LExpr
%name calcPrograma Programa

%tokentype { Token }
%error { parseError }

%token
  '+' {ADD}
  '-' {SUB}
  '*' {MUL}
  '/' {DIV}
  '(' {LPAR}
  ')' {RPAR}
  IntNum {INT $$}
  DoubleNum {DOUBLE $$}
  Id {ID $$}
  StringLit {LSTRING $$}

  '==' {REQ}
  '/=' {RDIF}
  '<'  {RLT}
  '>'  {RGT}
  '<=' {RLE}
  '>=' {RGE}

  And  {AND}
  Or   {OR}
  Not  {NOT}

  IntType    {INT_T}  
  DoubleType {DOUBLE_T}
  StringType {STRING_T}
  VoidType   {VOID}

  ',' {COMMA}
  ';' {SEMICOLON}
  '{' {LBRACE}
  '}' {RBRACE}

  If    {IF}
  Else  {ELSE}
  While {WHILE}

  '='    {ASSIGN}
  Return {RETURN}

  Read  {READ}
  Print {PRINT}

%left '+' '-'
%left '*' '/'
%left And Or
%%
Expr  : Expr '+' Term       {Add $1 $3}
      | Expr '-' Term       {Sub $1 $3}
      | Term                {$1}

Term  : Term  '*' Factor    {Mul $1 $3}
      | Term '/' Factor     {Div $1 $3}
      | Factor              {$1}

Factor : IntNum             {Const (CInt $1)}
       | DoubleNum          {Const (CDouble $1)}
       | Id                 {IdVar $1}
	     | '-' Factor         {Neg $2}
       | '(' Expr ')'       {$2}

RExpr  : Expr '==' Expr     {Req $1 $3}
       | Expr '/=' Expr     {Rdif $1 $3}
       | Expr '<' Expr      {Rlt $1 $3}
       | Expr '>' Expr      {Rgt $1 $3}
       | Expr '<=' Expr     {Rle $1 $3}
       | Expr '>=' Expr     {Rge $1 $3}

LExpr  : LExpr And LExpr    {And $1 $3}
       | LExpr Or LExpr     {Or $1 $3}
       | LFactor            {$1}

LFactor : Not LFactor       {Not $2}
        | '(' LExpr ')'     {$2}
        | RExpr             {Rel $1}




Programa : ListaFuncoes BlocoPrincipal {Prog (map fst $1) (map snd $1) (fst $2) (snd $2)}
         | BlocoPrincipal              {Prog [] [] (fst $1) (snd $1)}

ListaFuncoes : ListaFuncoes Funcao {$1 ++ [$2]}
             | Funcao {[$1]}

Funcao : TipoRet Id '(' ParamFormais ')' BlocoPrincipal {($2 :->: ($4, $1), ($2, $4 ++ fst $6, snd $6))}
       | TipoRet Id '(' ')' BlocoPrincipal              {($2 :->: ([], $1), ($2, fst $5, snd $5))}

TipoRet : Tipo {$1}
        | VoidType {TVoid}

ParamFormais : ParamFormais ',' ParamFormal {$1 ++ [snd $3 :#: (fst $3, length $1)]}
             | ParamFormal                  {[snd $1 :#: (fst $1, 0)]}

ParamFormal : Tipo Id {($1, $2)}

BlocoPrincipal : '{' Declaracoes ListaCmd '}' {($2, $3)}
               | '{' ListaCmd '}'             {([], $2)}

Declaracoes : Declaracoes Declaracao {$1 ++ $2} -- Declaracao já é uma lista
            | Declaracao             {$1} 

Declaracao :: {[Var]}
Declaracao : Tipo ListaId ';' {map (\x -> x :#: ($1, 0)) $2}

Tipo : IntType    {TInt}
     | DoubleType {TDouble}
     | StringType {TString}

ListaId : ListaId ',' Id {$1 ++ [$3]}
        | Id             {[$1]}

Comando : CmdSe       {$1}
        | CmdEnquanto {$1}
        | CmdAtrib    {$1}
        | CmdEscrita  {$1}
        | CmdLeitura  {$1}
        | Retorno     {$1}
        | ChamadaProc {$1} 

CmdSe : If '(' LExpr ')' Bloco            {If $3 $5 []}
      | If '(' LExpr ')' Bloco Else Bloco {If $3 $5 $7}

CmdEnquanto : While '(' LExpr ')' Bloco {While $3 $5}

CmdAtrib : Id '=' Expr ';'      {Atrib $1 $3}
         | Id '=' StringLit ';' {Atrib $1 (Lit $3)}

CmdLeitura : Read '(' Id ')' ';' {Leitura $3}

CmdEscrita : Print '(' Expr ')' ';' {Imp $3}
           | Print '(' StringLit ')' ';' {Imp (Lit $3)}


Retorno : Return Expr ';'      {Ret (Just $2)}
        | Return StringLit ';' {Ret (Just (Lit $2))}
        | Return ';'           {Ret Nothing}

ChamadaProc : ChamadaFuncao ';' {Proc (fst $1) (snd $1)}

ChamadaFuncao : Id '(' ParamReais ')' {($1, $3)}
              | Id '(' ')'            {($1, [])}

ParamReais : ParamReais ',' ParamReal {$1 ++ [$3]}
           | ParamReal                {[$1]}

ParamReal : Expr      {$1}
          | StringLit {Lit $1}

Bloco : '{' ListaCmd '}' {$2}

ListaCmd : ListaCmd Comando {$1 ++ [$2]}
         | Comando          {[$1]}
{
parseError :: [Token] -> a
parseError s = error ("Parse error:" ++ show s)

main = do putStr "Expressão:"
          s <- getContents
          let a = calcPrograma (L.alexScanTokens s)
          print a
          -- print (eval [] a)
}
