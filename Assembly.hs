module Assembly where

import Control.Monad.State
import AST

novoLabel :: State Int String 
novoLabel =
  do {
    n <- get;
    put (n+1);
    return ("l" ++ show n)
  }

genCab nome = return (".class public "
                       ++ nome ++ 
                      "\n.super java/lang/Object\n\n.method public <init>()V\n\taload_0\n\tinvokenonvirtual java/lang/Object/<init>()V\n\treturn\n.end method\n\n")

genMainCab s l = return (".method public static main([Ljava/lang/String;)V" ++
                         "\n\t.limit stack " ++ show s ++
                         "\n\t.limit locals " ++ show l ++ "\n\n")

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
    return (e1' ++ e2' ++ genRel t1 t2 v "ge" ++ "\tgoto" ++ f ++ "\n")
  } 

genExprR c tab fun v f (Rlt e1 e2) =
  do {
    (t1, e1') <- genExpr c tab fun e1;
    (t2, e2') <- genExpr c tab fun e2;
    return (e1' ++ e2' ++ genRel t1 t2 v "lt" ++ "\tgoto" ++ f ++ "\n")
  } 

--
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

genInt :: Int -> String
genInt i
    | i == -1 = "\ticonst_m1\n"
    | i >= 0 && i <= 5 = "\ticonst_" ++ show i ++ "\n"
    | i >= -128 && i <= 127 = "\tbipush " ++ show i ++ "\n"
    | otherwise = "\tldc " ++ show i ++ "\n"

genDouble :: Double -> String
genDouble d = "\t" ++ "ldc2_w " ++ show d ++ "\n"
-- 

genOp :: Tipo -> String -> String
genOp TInt op =
  "\t" ++ "i" ++ op ++ "\n"

genOp TDouble op =
  "\t" ++ "d" ++ op ++ "\n"

genOp t _ =
  error ("operacao aritmetica invalida para " ++ show t)
-- 

genExpr :: Id -> [Var] -> [Funcao] -> Expr -> State Int (Tipo, String)
genExpr c tab fun (Const (CInt i)) = return (TInt, genInt i)
genExpr c tab fun (Const (CDouble d)) = return (TDouble, genDouble d)
genExpr c tab fun (Add e1 e2) =
  genExprAux c tab fun e1 e2 "add"

genExpr c tab fun (Sub e1 e2) =
  genExprAux c tab fun e1 e2 "sub"

genExpr c tab fun (Mul e1 e2) =
    genExprAux c tab fun e1 e2 "mul"

genExpr c tab fun (Div e1 e2) =
    genExprAux c tab fun e1 e2 "div"

genExprAux :: Id -> [Var] -> [Funcao] -> Expr -> Expr -> String -> State Int (Tipo, String)
genExprAux c tab fun e1 e2 op =
  do {
   (t1, e1') <- genExpr c tab fun e1;
   (t2, e2') <- genExpr c tab fun e2;
   return (t1, e1' ++ e2' ++ genOp t1 op)

  }

genCmd :: Id -> [Var] -> [Funcao] -> Comando -> State Int String
genCmd c tab fun (While e b) =
  do {
   li <- novoLabel;
   lv <- novoLabel;
   lf <- novoLabel;
   e' <- genExprL c tab fun lv lf e;
   b' <- genBloco c tab fun b;
   return (li ++ ":\n" ++ e' ++ lv ++ ":\n" ++ b' ++ "\tgoto " ++ li ++ "\n" ++ lf ++ ":\n")
  }


genBloco :: Id -> [Var] -> [Funcao] -> Bloco -> State Int String
genBloco _ _ _ [] = return ""
genBloco c tab fun (cmd:cmds) =
  do {
    cmd' <- genCmd c tab fun cmd;
    cmds' <- genBloco c tab fun cmds;
    return (cmd' ++ cmds')
  }
  
gerar :: 
gerar nome p = fst $ runState (genProg nome p) 0

genProg
