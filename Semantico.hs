module Semantico (semantico) where

import AST
import Result
import Control.Monad (when)
import Data.List (nub)

-- Ambiente: tabela global (funcoes) + tabela local (parametros e locais)
data Env = Env
  { envNome  :: Id        -- funcao atual (so para mensagens)
  , envFuncs :: [Funcao]  -- tabela de simbolos global
  , envVars  :: [Var]     -- tabela de simbolos local
  , envRet   :: Tipo      -- tipo de retorno da funcao atual
  }

-- TVoid e usado internamente como "tipo invalido": o erro ja foi
-- emitido na origem, entao nao se emitem erros em cascata.
type TExpr = (Tipo, Expr)

ctx :: Env -> String
ctx env = "na funcao " ++ envNome env ++ ": "

lookupVar :: Env -> Id -> Maybe Tipo
lookupVar env x = case [t | n :#: (t, _) <- envVars env, n == x] of
  (t:_) -> Just t
  []    -> Nothing

lookupFun :: Env -> Id -> Maybe ([Var], Tipo)
lookupFun env f = case [(ps, rt) | n :->: (ps, rt) <- envFuncs env, n == f] of
  (p:_) -> Just p
  []    -> Nothing

-- ===================== Programa =====================

semantico :: Programa -> Result Programa
semantico (Prog fs corpos vs bloco) = do
  reportDups "funcao" [n | n :->: _ <- fs]
  corpos' <- mapM (checkCorpo fs) corpos
  let envMain = Env "main" fs vs TVoid
  reportDups "variavel (em main)" [n | n :#: _ <- vs]
  bloco' <- checkBloco envMain bloco
  return (Prog fs corpos' vs bloco')

checkCorpo :: [Funcao] -> (Id, [Var], Bloco) -> Result (Id, [Var], Bloco)
checkCorpo fs (nome, locais, bloco) = do
  let (ps, rt) = case [(p, r) | n :->: (p, r) <- fs, n == nome] of
                   (x:_) -> x
                   []    -> ([], TVoid)
      todas = ps ++ locais
      env   = Env nome fs todas rt
  reportDups ("variavel (em " ++ nome ++ ")") [n | n :#: _ <- todas]
  bloco' <- checkBloco env bloco
  return (nome, locais, bloco')

reportDups :: String -> [Id] -> Result ()
reportDups what ns =
  mapM_ (\n -> errorMsg (what ++ " " ++ n ++ " declarada mais de uma vez"))
        (duplicados ns)

duplicados :: [Id] -> [Id]
duplicados ns = nub [n | (i, n) <- zip [0 ..] ns, n `elem` take i ns]

-- ===================== Comandos =====================

checkBloco :: Env -> Bloco -> Result Bloco
checkBloco env = mapM (checkCmd env)

checkCmd :: Env -> Comando -> Result Comando
checkCmd env cmd = case cmd of
  If c t e  -> If <$> checkL env c <*> checkBloco env t <*> checkBloco env e
  While c b -> While <$> checkL env c <*> checkBloco env b

  Atrib x e -> do
    te <- infere env e
    case lookupVar env x of
      Nothing -> do
        errorMsg (ctx env ++ "variavel " ++ x ++ " nao declarada")
        return (Atrib x (snd te))
      Just tv -> Atrib x <$> coage env ("atribuicao a " ++ x) tv te

  Leitura x -> do
    case lookupVar env x of
      Nothing -> errorMsg (ctx env ++ "variavel " ++ x ++ " nao declarada")
      Just _  -> return ()
    return (Leitura x)

  Imp e -> do
    (_, e') <- infere env e
    return (Imp e')

  Ret Nothing -> do
    when (envRet env /= TVoid) $
      errorMsg (ctx env ++ "return sem valor em funcao que retorna " ++ show (envRet env))
    return (Ret Nothing)

  Ret (Just e) -> do
    te <- infere env e
    if envRet env == TVoid
      then do
        errorMsg (ctx env ++ "return com valor em funcao void")
        return (Ret (Just (snd te)))
      else Ret . Just <$> coage env "retorno" (envRet env) te

  Proc f args -> do
    (_, args') <- checkCall env f args
    return (Proc f args')

-- ===================== Expressoes =====================

infere :: Env -> Expr -> Result TExpr
infere env e = case e of
  Const (CInt _)    -> return (TInt, e)
  Const (CDouble _) -> return (TDouble, e)
  Lit _             -> return (TString, e)

  IdVar x -> case lookupVar env x of
    Just t  -> return (t, e)
    Nothing -> do
      errorMsg (ctx env ++ "variavel " ++ x ++ " nao declarada")
      return (TVoid, e)

  Add a b -> aritm env Add a b
  Sub a b -> aritm env Sub a b
  Mul a b -> aritm env Mul a b
  Div a b -> aritm env Div a b

  Neg a -> do
    (t, a') <- infere env a
    if t == TString
      then do
        errorMsg (ctx env ++ "operador - nao se aplica a string")
        return (TVoid, Neg a')
      else return (t, Neg a')

  Chamada f args -> do
    (t, args') <- checkCall env f args
    case lookupFun env f of
      Just (_, TVoid) -> errorMsg (ctx env ++ "funcao void " ++ f ++ " usada em expressao")
      _               -> return ()
    return (t, Chamada f args')

  IntDouble a -> do { (_, a') <- infere env a; return (TDouble, IntDouble a') }
  DoubleInt a -> do { (_, a') <- infere env a; return (TInt, DoubleInt a') }

aritm :: Env -> (Expr -> Expr -> Expr) -> Expr -> Expr -> Result TExpr
aritm env con a b = do
  ta <- infere env a
  tb <- infere env b
  (t, x, y) <- unifica env False ta tb
  return (t, con x y)

-- Tipo comum dos operandos, inserindo IntDouble no operando int quando
-- o outro e double. O Bool diz se string e permitido (relacionais).
unifica :: Env -> Bool -> TExpr -> TExpr -> Result (Tipo, Expr, Expr)
unifica env permiteStr (ta, a) (tb, b)
  | ta == TVoid || tb == TVoid = return (TVoid, a, b)
  | ta == TString && tb == TString =
      if permiteStr
        then return (TString, a, b)
        else do
          errorMsg (ctx env ++ "string nao pode ser usado em expressao aritmetica")
          return (TVoid, a, b)
  | ta == TString || tb == TString = do
      errorMsg (ctx env ++ "tipos incompativeis na expressao: "
                ++ show ta ++ " e " ++ show tb)
      return (TVoid, a, b)
  | ta == tb  = return (ta, a, b)
  | ta == TInt = return (TDouble, IntDouble a, b)
  | otherwise  = return (TDouble, a, IntDouble b)

-- Coercao de um valor para o tipo esperado (atribuicao, parametro, retorno)
coage :: Env -> String -> Tipo -> TExpr -> Result Expr
coage env onde esperado (t, e)
  | t == TVoid || t == esperado = return e
  | esperado == TDouble && t == TInt = return (IntDouble e)
  | esperado == TInt && t == TDouble = do
      warningMsg (ctx env ++ "conversao de double para int em " ++ onde)
      return (DoubleInt e)
  | otherwise = do
      errorMsg (ctx env ++ "tipos conflitantes em " ++ onde ++ ": esperado "
                ++ show esperado ++ ", encontrado " ++ show t)
      return e

checkCall :: Env -> Id -> [Expr] -> Result (Tipo, [Expr])
checkCall env f args = do
  targs <- mapM (infere env) args
  case lookupFun env f of
    Nothing -> do
      errorMsg (ctx env ++ "funcao " ++ f ++ " nao declarada")
      return (TVoid, map snd targs)
    Just (ps, rt)
      | length ps /= length args -> do
          errorMsg (ctx env ++ "chamada de " ++ f ++ " com numero errado de parametros: esperado "
                    ++ show (length ps) ++ ", recebido " ++ show (length args))
          return (rt, map snd targs)
      | otherwise -> do
          args' <- sequence
            [ coage env ("parametro " ++ show i ++ " da chamada de " ++ f) pt ta
            | (i, (_ :#: (pt, _)), ta) <- zip3 [1 :: Int ..] ps targs ]
          return (rt, args')

-- ===================== Expressoes relacionais e logicas =====================

checkR :: Env -> ExprR -> Result ExprR
checkR env r = case r of
  Req a b  -> rel Req a b
  Rdif a b -> rel Rdif a b
  Rlt a b  -> rel Rlt a b
  Rgt a b  -> rel Rgt a b
  Rle a b  -> rel Rle a b
  Rge a b  -> rel Rge a b
  where
    rel con a b = do
      ta <- infere env a
      tb <- infere env b
      (_, x, y) <- unifica env True ta tb
      return (con x y)

checkL :: Env -> ExprL -> Result ExprL
checkL env l = case l of
  And a b -> And <$> checkL env a <*> checkL env b
  Or a b  -> Or  <$> checkL env a <*> checkL env b
  Not a   -> Not <$> checkL env a
  Rel r   -> Rel <$> checkR env r
