{-# LANGUAGE BlockArguments #-}
{- HLINT ignore "Use uncurry" -}
{- HLINT ignore "Use evalState" -}
module Assembly where

import Control.Monad.State
import AST
import Alocacao

stackLimit = 10
novoLabel :: State Int String 
novoLabel =
  do {
    n <- get;
    put (n+1);
    return ("l" ++ show n)
  }

genCab nome = return (".class public "
                       ++ nome ++ 
                      "\n.super java/lang/Object\n\n" ++
                      ".field private static entrada Ljava/util/Scanner;\n\n" ++

                      ".method static <clinit>()V\n" ++
                       "\t.limit stack 3\n" ++
                       "\t.limit locals 0\n\n" ++
                       "\tnew java/util/Scanner\n" ++
                       "\tdup\n" ++
                       "\tgetstatic java/lang/System/in Ljava/io/InputStream;\n" ++
                       "\tinvokespecial java/util/Scanner/<init>(Ljava/io/InputStream;)V\n" ++
                       "\tputstatic " ++ nome ++ "/entrada Ljava/util/Scanner;\n" ++
                       "\treturn\n" ++
                       ".end method\n\n" ++

                      ".method public <init>()V\n" ++
                      "\t.limit stack 1\n" ++
                      "\t.limit locals 1\n" ++
                      "\taload_0\n" ++
                      "\tinvokespecial java/lang/Object/<init>()V\n" ++
                      "\treturn\n" ++
                      ".end method\n\n")

genMainCab stack locals = return (".method public static main([Ljava/lang/String;)V" ++
                         "\n\t.limit stack " ++ show stack ++
                         "\n\t.limit locals " ++ show locals ++ "\n\n")

-- expressões lógicas
-- v = destino para verdadeiro, f = destino para falso (labels)
genExprL :: Id -> [Var] -> [Funcao] -> String -> String -> ExprL -> State Int String
genExprL c tab fun v f (And e1 e2) =
  do {
    l1 <- novoLabel;
    e1' <- genExprL c tab fun l1 f e1;
    e2' <- genExprL c tab fun v f e2;
    return (e1' ++ l1 ++ ":\n" ++ e2')
  }

genExprL c tab fun v f (Or e1 e2) =
  do {
    l1 <- novoLabel;
    e1' <- genExprL c tab fun v l1 e1;
    e2' <- genExprL c tab fun v f e2;
    return (e1' ++ l1 ++ ":\n" ++ e2')
  }

genExprL c tab fun v f (Not e1) =
  genExprL c tab fun f v e1 -- só trocar v e f

genExprL c tab fun v f (Rel e1) =
  genExprR c tab fun v f e1

-- 
-- expressões r

genExprR :: Id -> [Var] -> [Funcao] -> String -> String -> ExprR -> State Int String
genExprR c tab fun v f (Req e1 e2) =
  do {
    (t1, e1') <- genExpr c tab fun e1;
    (t2, e2') <- genExpr c tab fun e2;
    -- return (e1'++e2'++genRel t1 t2 v "eq"++"\tgoto "++f++"\n")
    return (e1' ++ e2' ++ genRel t1 t2 v "eq" ++ "\tgoto " ++ f ++ "\n")
  }

genExprR c tab fun v f (Rdif e1 e2) =
  do {
    (t1, e1') <- genExpr c tab fun e1;
    (t2, e2') <- genExpr c tab fun e2;
    return (e1' ++ e2' ++ genRel t1 t2 v "ne" ++ "\tgoto " ++ f ++ "\n")
  }

genExprR c tab fun v f (Rle e1 e2) =
  do {
    (t1, e1') <- genExpr c tab fun e1;
    (t2, e2') <- genExpr c tab fun e2;
    return (e1' ++ e2' ++ genRel t1 t2 v "le" ++ "\tgoto " ++ f ++ "\n")
  } 

genExprR c tab fun v f (Rgt e1 e2) =
  do {
    (t1, e1') <- genExpr c tab fun e1;
    (t2, e2') <- genExpr c tab fun e2;
    return (e1' ++ e2' ++ genRel t1 t2 v "gt" ++ "\tgoto " ++ f ++ "\n")
  } 

genExprR c tab fun v f (Rge e1 e2) =
  do {
    (t1, e1') <- genExpr c tab fun e1;
    (t2, e2') <- genExpr c tab fun e2;
    return (e1' ++ e2' ++ genRel t1 t2 v "ge" ++ "\tgoto " ++ f ++ "\n")
  } 

genExprR c tab fun v f (Rlt e1 e2) =
  do {
    (t1, e1') <- genExpr c tab fun e1;
    (t2, e2') <- genExpr c tab fun e2;
    return (e1' ++ e2' ++ genRel t1 t2 v "lt" ++ "\tgoto " ++ f ++ "\n")
  } 

-- gera código para expressões relacionais
genRel :: Tipo -> Tipo -> String -> String -> String
genRel TInt TInt label op =
   "\t" ++ "if_icmp" ++ op ++ " " ++ label ++ "\n"

genRel TDouble TDouble label op =
 "\t" ++ "dcmpg" ++ "\n\t" ++ "if" ++ op ++ " " ++ label ++ "\n"

genRel TString TString label op =
 "\t" ++ "if_acmp" ++ op ++ " " ++ label ++ "\n"

genRel t1 t2 _ _ =
  error ("comparacao entre os tipos" ++ show t1 ++ "e " ++ show t2 ++ "nao eh suportada")

--

-- gera código para criação de constantes
genInt :: Int -> String
genInt i
    | i == -1 = "\ticonst_m1\n"
    | i >= 0 && i <= 5 = "\ticonst_" ++ show i ++ "\n"
    | i >= -128 && i <= 127 = "\tbipush " ++ show i ++ "\n"
    | otherwise = "\tldc " ++ show i ++ "\n"

genDouble :: Double -> String
genDouble d = "\t" ++ "ldc2_w " ++ show d ++ "\n"
-- 

-- gera código para operacoes (iadd, dsub...)
genOp :: Tipo -> String -> String
genOp TInt op =
  "\t" ++ "i" ++ op ++ "\n"

genOp TDouble op =
  "\t" ++ "d" ++ op ++ "\n"

genOp t _ =
  error ("operacao aritmetica invalida para " ++ show t)
-- 

-- gera codigo para carregar variaveis da pilha
genLoad :: Tipo -> Int -> String
genLoad TInt pos =
  "\t" ++ "iload " ++ show pos ++ "\n"

genLoad TDouble pos =
  "\t" ++ "dload " ++ show pos ++ "\n"

genLoad TString pos =
  "\t" ++ "aload " ++ show pos ++ "\n"

genLoad TVoid _ =
  error "nao eh possivel carregar variavel de tipo void"


genExpr :: Id -> [Var] -> [Funcao] -> Expr -> State Int (Tipo, String)

-- 
-- auxiliar para o gerador de funções binárias (a + b, a * b...)
genExprBinAux :: Id -> [Var] -> [Funcao] -> Expr -> Expr -> String -> State Int (Tipo, String)
genExprBinAux c tab fun e1 e2 op =
  do {
   (t1, e1') <- genExpr c tab fun e1;
   (t2, e2') <- genExpr c tab fun e2;
   return (t1, e1' ++ e2' ++ genOp t1 op)

  }

-- busca uma variavel na tabela
buscaVar :: Id -> [Var] -> Maybe (Tipo, Int) 
buscaVar _ [] = Nothing
buscaVar busca ((nome :#: (tipo, pos)) : vars)
  | busca == nome = Just (tipo, pos)
  | otherwise = buscaVar busca vars

-- busca uma variavel na tabela de funcoes
buscaFuncao :: Id -> [Funcao] -> Maybe ([Var], Tipo)
buscaFuncao _ [] = Nothing
buscaFuncao busca ((nome :->: (params, tipoRetorno)) : fs)
  | busca == nome = Just (params, tipoRetorno)
  | otherwise = buscaFuncao busca fs

tipoVar :: Var -> Tipo
tipoVar (nome :#: (tipo, pos)) = tipo

-- retorna o descritor do tipo em bytecode
tipoJVM :: Tipo -> String
tipoJVM TInt = "I"
tipoJVM TDouble = "D"
tipoJVM TString = "Ljava/lang/String;"
tipoJVM TVoid = "V"

tipoVarJVM :: Var -> String
tipoVarJVM var = tipoJVM (tipoVar var)

-- constantes
genExpr c tab fun (Const (CInt i)) = return (TInt, genInt i)
genExpr c tab fun (Const (CDouble d)) = return (TDouble, genDouble d)

-- operacoes binarias
genExpr c tab fun (Add e1 e2) =
  genExprBinAux c tab fun e1 e2 "add"

genExpr c tab fun (Sub e1 e2) =
  genExprBinAux c tab fun e1 e2 "sub"

genExpr c tab fun (Mul e1 e2) =
    genExprBinAux c tab fun e1 e2 "mul"

genExpr c tab fun (Div e1 e2) =
    genExprBinAux c tab fun e1 e2 "div"

-- negacao
genExpr c tab fun (Neg e) =
  do {
    (tipo, e') <- genExpr c tab fun e;
    return (tipo, e' ++ genOp tipo "neg")
  }

-- carrega variavel pelo nome
genExpr c tab fun (IdVar nome) =
  case buscaVar nome tab of
    Just (tipo, pos) ->
      return (tipo, genLoad tipo pos)
    Nothing ->
      error ("Variavel nao encontrada: " ++ nome)

-- gera chamada de funcao pelo nome
genExpr c tab fun (Chamada nome args) =
  case buscaFuncao nome fun of
    Just (params, retorno) ->
      do {
        args' <- mapM (genExpr c tab fun) args; -- args = [(Tipo, String (código))]
        let {
            tiposParams = concatMap tipoVarJVM params;
            tipoRetorno = tipoJVM retorno;
            codigoArgs = concatMap snd args'; -- pega o codigo jvm dos args
            };
        return (retorno,
                codigoArgs ++
                "\t" ++ "invokestatic " ++ c ++ "/" ++ nome ++
                "(" ++ tiposParams ++ ")" ++ tipoRetorno ++ "\n");
      }
    Nothing ->
      error ("Funcao nao encontrada: " ++ nome)

-- carrega string literal
genExpr c tab fun (Lit s) =
  return (TString, "\t" ++ "ldc " ++ show s ++ "\n")

-- codigo para converter entre tipos
genExpr c tab fun (IntDouble e) =
  do {
    (tipo, codigo) <- genExpr c tab fun e;
    if tipo == TInt 
      then return (TDouble, codigo ++ "\t" ++ "i2d" ++ "\n")
      else error "tentando usar IntDouble em algo que nao eh int"
  }
genExpr c tab fun (DoubleInt e) =
  do {
    (tipo, codigo) <- genExpr c tab fun e;
    if tipo == TDouble 
      then return (TInt, codigo ++ "\t" ++ "d2i" ++ "\n")
      else error "tentando usar DoubleInt algo que nao eh double"
  }

-- codigo para armazenar valor
genStore :: Tipo -> Int -> String
genStore TInt pos = "\t" ++ "istore " ++ show pos ++ "\n"
genStore TDouble pos = "\t" ++ "dstore " ++ show pos ++ "\n"
genStore TString pos = "\t" ++ "astore " ++ show pos ++ "\n"
genStore TVoid _ = error "nao eh possivel armazenar algo do tipo void"

-- necessario para genCmd Proc (descartar resultado nao usado)
descartarRetorno :: Tipo -> String
descartarRetorno TVoid   = ""
descartarRetorno TDouble = "\tpop2\n"
descartarRetorno _       = "\tpop\n"

genCmd :: Id -> [Var] -> [Funcao] -> Comando -> State Int String
genCmd c tab fun (While e b) =
  do {
   li <- novoLabel;
   lv <- novoLabel;
   lf <- novoLabel;
   e' <- genExprL c tab fun lv lf e;
   b' <- genBloco c tab fun b;
   return (li ++ ":\n" ++ e' ++ lv ++ ":\n" ++ b' ++ "\tgoto " ++ li ++ "\n" ++ lf ++ ":\n\tnop\n")
  }

genCmd c tab fun (If e b1 b2) =
  do {
    lv <- novoLabel;
    lf <- novoLabel;
    lend <- novoLabel;
    e' <- genExprL c tab fun lv lf e;
    b1' <- genBloco c tab fun b1;
    b2' <- genBloco c tab fun b2;
    return (e' ++ lv ++ ":\n" ++ b1' ++
            "\tgoto " ++ lend ++ "\n" ++
            lf ++ ":\n" ++ b2' ++ lend ++ ":\n\tnop\n");
  }

genCmd c tab fun (Atrib nome e) =
  case buscaVar nome tab of
    Just (tipo, pos) ->
      do {
        (tipoExpr, e') <- genExpr c tab fun e;
        if tipo == tipoExpr
          then return (e' ++ genStore tipo pos)
          else error ("tipo incorreto na atribuicao de " ++ nome)
      }
    Nothing ->
      error ("Variavel nao encontrada: " ++ nome)

genCmd c tab fun (Leitura nome) =
  case buscaVar nome tab of
    Just (TInt, pos) ->
      return ("\tgetstatic " ++ c ++ "/entrada Ljava/util/Scanner;\n" ++
              "\tinvokevirtual java/util/Scanner/nextInt()I\n" ++
              "\tistore " ++ show pos ++ "\n")

    Just (TDouble, pos) ->
      return ("\tgetstatic " ++ c ++ "/entrada Ljava/util/Scanner;\n" ++
              "\tinvokevirtual java/util/Scanner/nextDouble()D\n" ++
              "\tdstore " ++ show pos ++ "\n")

    Just (TString, pos) ->
      return ("\tgetstatic " ++ c ++ "/entrada Ljava/util/Scanner;\n" ++
              "\tinvokevirtual java/util/Scanner/next()Ljava/lang/String;\n" ++
              "\tastore " ++ show pos ++ "\n")

    Just (TVoid, _) ->
      error "Nao eh possivel ler uma variavel void"

    Nothing ->
      error ("Variavel nao encontrada: " ++ nome)

genCmd c tab fun (Imp e) =
  do {
    (tipo, e') <- genExpr c tab fun e;
    let { descritor = case tipo of
                      TInt -> "(I)V"
                      TDouble -> "(D)V"
                      TString -> "(Ljava/lang/String;)V"
                      TVoid -> error "nao eh possivel imprimir void";
        };
    return ("\tgetstatic java/lang/System/out Ljava/io/PrintStream;\n" ++
            e' ++
          "\tinvokevirtual java/io/PrintStream/println" ++ descritor ++ "\n")

  }

genCmd c tab fun (Ret Nothing) = return ("\t" ++ "return" ++ "\n")
genCmd c tab fun (Ret (Just e)) =
  do {
    (tipo, e') <- genExpr c tab fun e;
    let { codigo = case tipo of
                  TInt -> "ireturn"
                  TDouble -> "dreturn"
                  TString -> "areturn"
                  TVoid  -> error "retorno void deve ser feito sem parametros"
        };
    return (e' ++ "\t" ++ codigo ++ "\n")
  }

genCmd c tab fun (Proc nome args) =
  do {
    (tipo, codigo) <- genExpr c tab fun (Chamada nome args);
    return (codigo ++ descartarRetorno tipo)
  }  


genBloco :: Id -> [Var] -> [Funcao] -> Bloco -> State Int String
genBloco _ _ _ [] = return ""
genBloco c tab fun (cmd:cmds) =
  do {
    cmd' <- genCmd c tab fun cmd;
    cmds' <- genBloco c tab fun cmds;
    return (cmd' ++ cmds')
  }
  
limiteVariaveisLocais vars =
  maximum (1 : [pos + tamanhoSlot tipo | (_ :#: (tipo, pos)) <- vars])

genFunc :: Id -> [Funcao] -> Funcao -> (Id, [Var], Bloco) -> State Int String
genFunc c fun (nome :->: (params, retorno)) (nomeCorpo, locais, bloco)
  | nome /= nomeCorpo =
      error ("assinatura e corpo estao diferentes: " ++ nome ++ "e " ++ nomeCorpo) 
  | otherwise =
    let {
      tab = params ++ locais;
      codRetorno = if retorno == TVoid then "\treturn\n" else "";
    }
    in
    do {
      codigo <- genBloco c tab fun bloco;
      return (".method public static " ++
              nome ++
              "(" ++
              concatMap tipoVarJVM params ++
              ")" ++
              tipoJVM retorno ++ "\n" ++

              "\t.limit stack " ++ show stackLimit ++ "\n" ++
              "\t.limit locals " ++
              show (limiteVariaveisLocais tab) ++ "\n\n" ++

              codigo ++
              codRetorno ++
              ".end method\n\n")
    }
 
genMain :: Id -> [Var] -> [Funcao] -> Bloco -> State Int String
genMain c tab fun bloco =
  do {
    cab <- genMainCab stackLimit (limiteVariaveisLocais tab);
    codigo <- genBloco c tab fun bloco;
    return (cab ++ codigo ++ "\t" ++ "return\n" ++ ".end method\n\n")
  }

gerar :: Id -> Programa -> String
gerar nome p = fst $ runState (genProg nome p) 0

genProg :: Id -> Programa -> State Int String
genProg c (Prog fs corpos vars bloco) =
  do {
    cab <- genCab c;
    funcoes <- mapM (\(f, corpo) -> genFunc c fs f corpo) (zip fs corpos);
    main <- genMain c vars fs bloco;
    return (cab ++ concat funcoes ++ main)
  }

