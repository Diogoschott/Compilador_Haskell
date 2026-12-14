module Semantico (checkPrograma) where

import Control.Monad (when)
import AST
import Result


-- Tudo que o verificador precisa saber enquanto analisa UMA função:
--   nomeFunc    : nome da função (só para deixar as mensagens mais claras)
--   tabGlobal   : tabela de símbolos global (assinaturas de todas as funções)
--   tabLocal    : tabela de símbolos local (parâmetros + variáveis locais)
--   tipoRetorno : tipo de retorno declarado da função em análise


data Env = Env
  { nomeFunc    :: Id
  , tabGlobal   :: [Funcao]
  , tabLocal    :: [Var]
  , tipoRetorno :: Tipo
  }

type TipoE = Maybe Tipo


buscaFuncao :: Id -> [Funcao] -> Maybe ([Var], Tipo)
buscaFuncao f tab =
  case [ (ps, t) | (g :->: (ps, t)) <- tab, g == f ] of
    (x:_) -> Just x
    []    -> Nothing

buscaVar :: Id -> [Var] -> Maybe Tipo
buscaVar x tab =
  case [ t | (y :#: (t, _)) <- tab, y == x ] of
    (t:_) -> Just t
    []    -> Nothing

nomeTipo :: Tipo -> String
nomeTipo TInt    = "int"
nomeTipo TDouble = "double"
nomeTipo TString = "string"
nomeTipo TVoid   = "void"

-- Erro / advertência com o nome da função na frente.
erro :: Env -> String -> Result ()
erro env s = errorMsg ("[" ++ nomeFunc env ++ "] " ++ s)

aviso :: Env -> String -> Result ()
aviso env s = warningMsg ("[" ++ nomeFunc env ++ "] " ++ s)

-- ===========================================================================
-- 3. Coerção: "esta expressão de tipo X vai para um lugar que espera tipo Y"
--    Usada em atribuição, parâmetros de chamada e return.
-- ===========================================================================

coage :: Env -> String -> Tipo -> TipoE -> Expr -> Result Expr
coage _   _   _        Nothing     e = return e        -- erro já reportado
coage env ctx esperado (Just real) e
  | esperado == TDouble && real == TInt =               -- int -> double (sem aviso)
      return (IntDouble e)
  | esperado == TInt && real == TDouble = do            -- double -> int (com aviso)
      aviso env ("conversão de double para int (possível perda de precisão) " ++ ctx)
      return (DoubleInt e)
  | esperado == real && real /= TVoid =                 -- mesmo tipo: nada a fazer
      return e
  | otherwise = do
      erro env ("tipos conflitantes " ++ ctx ++ ": esperado "
                ++ nomeTipo esperado ++ ", encontrado " ++ nomeTipo real)
      return e

-- ===========================================================================
-- 4. Expressões aritméticas
--    Devolvem (tipo da expressão, expressão possivelmente com conversões).
-- ===========================================================================

checkExpr :: Env -> Expr -> Result (TipoE, Expr)
checkExpr _ e@(Const (CInt _))    = return (Just TInt, e)
checkExpr _ e@(Const (CDouble _)) = return (Just TDouble, e)
checkExpr _ e@(Lit _)             = return (Just TString, e)

checkExpr env e@(IdVar x) =
  case buscaVar x (tabLocal env) of
    Just t  -> return (Just t, e)
    Nothing -> do
      erro env ("variável '" ++ x ++ "' não declarada")
      return (Nothing, e)

checkExpr env (Add a b) = aritmetica env "+" Add a b
checkExpr env (Sub a b) = aritmetica env "-" Sub a b
checkExpr env (Mul a b) = aritmetica env "*" Mul a b
checkExpr env (Div a b) = aritmetica env "/" Div a b

checkExpr env (Neg a) = do
  (ta, a') <- checkExpr env a
  case ta of
    Nothing                   -> return (Nothing, Neg a')
    Just t | ehNumerico t     -> return (ta, Neg a')
           | otherwise        -> do
               erro env ("operador '-' unário não se aplica ao tipo " ++ nomeTipo t)
               return (Nothing, Neg a')

checkExpr env (Chamada f args) = do
  (t, args') <- checkChamada env f args
  return (t, Chamada f args')

-- Conversões só são inseridas por este verificador; se aparecerem na entrada,
-- apenas revalidamos o que está dentro.
checkExpr env (IntDouble e) = do
  (_, e') <- checkExpr env e
  return (Just TDouble, IntDouble e')
checkExpr env (DoubleInt e) = do
  (_, e') <- checkExpr env e
  return (Just TInt, DoubleInt e')

ehNumerico :: Tipo -> Bool
ehNumerico t = t == TInt || t == TDouble

-- Operação binária aritmética: +, -, *, /
aritmetica :: Env -> String -> (Expr -> Expr -> Expr) -> Expr -> Expr
           -> Result (TipoE, Expr)
aritmetica env op cons a b = do
  (ta, a') <- checkExpr env a
  (tb, b') <- checkExpr env b
  case (ta, tb) of
    (Just TInt,    Just TInt)    -> return (Just TInt,    cons a' b')
    (Just TDouble, Just TDouble) -> return (Just TDouble, cons a' b')
    (Just TInt,    Just TDouble) -> return (Just TDouble, cons (IntDouble a') b')
    (Just TDouble, Just TInt)    -> return (Just TDouble, cons a' (IntDouble b'))
    (Nothing, _)                 -> return (Nothing, cons a' b')
    (_, Nothing)                 -> return (Nothing, cons a' b')
    (Just t1, Just t2)           -> do
      erro env ("operandos incompatíveis para '" ++ op ++ "': "
                ++ nomeTipo t1 ++ " e " ++ nomeTipo t2)
      return (Nothing, cons a' b')

-- ===========================================================================
-- 5. Chamada de função (vale para expressão e para comando)
-- ===========================================================================

checkChamada :: Env -> Id -> [Expr] -> Result (TipoE, [Expr])
checkChamada env f args = do
  checados <- mapM (checkExpr env) args          -- [(tipo, expr)] de cada argumento
  case buscaFuncao f (tabGlobal env) of
    Nothing -> do
      erro env ("função '" ++ f ++ "' não declarada")
      return (Nothing, map snd checados)
    Just (params, tret)
      | length params /= length args -> do
          erro env ("função '" ++ f ++ "' espera " ++ show (length params)
                    ++ " parâmetro(s), mas recebeu " ++ show (length args))
          return (Just tret, map snd checados)
      | otherwise -> do
          args' <- mapM conv (zip3 [1 :: Int ..] params checados)
          return (Just tret, args')
  where
    conv (i, _ :#: (tp, _), (ta, e)) =
      coage env ("no parâmetro " ++ show i ++ " da chamada de '" ++ f ++ "'") tp ta e

-- ===========================================================================
-- 6. Expressões relacionais e lógicas
-- ===========================================================================

checkExprR :: Env -> ExprR -> Result ExprR
checkExprR env (Req a b)  = relacional env "==" Req a b
checkExprR env (Rdif a b) = relacional env "/=" Rdif a b
checkExprR env (Rlt a b)  = relacional env "<"  Rlt a b
checkExprR env (Rgt a b)  = relacional env ">"  Rgt a b
checkExprR env (Rle a b)  = relacional env "<=" Rle a b
checkExprR env (Rge a b)  = relacional env ">=" Rge a b

relacional :: Env -> String -> (Expr -> Expr -> ExprR) -> Expr -> Expr
           -> Result ExprR
relacional env op cons a b = do
  (ta, a') <- checkExpr env a
  (tb, b') <- checkExpr env b
  case (ta, tb) of
    (Just TInt,    Just TInt)    -> return (cons a' b')
    (Just TDouble, Just TDouble) -> return (cons a' b')
    (Just TString, Just TString) -> return (cons a' b')   -- string só aqui
    (Just TInt,    Just TDouble) -> return (cons (IntDouble a') b')
    (Just TDouble, Just TInt)    -> return (cons a' (IntDouble b'))
    (Nothing, _)                 -> return (cons a' b')
    (_, Nothing)                 -> return (cons a' b')
    (Just t1, Just t2)           -> do
      erro env ("operandos incompatíveis para '" ++ op ++ "': "
                ++ nomeTipo t1 ++ " e " ++ nomeTipo t2)
      return (cons a' b')

checkExprL :: Env -> ExprL -> Result ExprL
checkExprL env (And a b) = do { a' <- checkExprL env a; b' <- checkExprL env b; return (And a' b') }
checkExprL env (Or  a b) = do { a' <- checkExprL env a; b' <- checkExprL env b; return (Or  a' b') }
checkExprL env (Not a)   = do { a' <- checkExprL env a; return (Not a') }
checkExprL env (Rel r)   = do { r' <- checkExprR env r; return (Rel r') }

-- ===========================================================================
-- 7. Comandos e blocos
-- ===========================================================================

checkBloco :: Env -> Bloco -> Result Bloco
checkBloco env = mapM (checkCmd env)

checkCmd :: Env -> Comando -> Result Comando

checkCmd env (If c t e) = do
  c' <- checkExprL env c
  t' <- checkBloco env t
  e' <- checkBloco env e
  return (If c' t' e')

checkCmd env (While c b) = do
  c' <- checkExprL env c
  b' <- checkBloco env b
  return (While c' b')

checkCmd env (DoWhile b c) = do
  b' <- checkBloco env b 
  c' <- checkExprL env c 
  return(DoWhile b' c')

checkCmd env (Atrib x e) = do
  (te, e') <- checkExpr env e
  case buscaVar x (tabLocal env) of
    Nothing -> do
      erro env ("variável '" ++ x ++ "' não declarada")
      return (Atrib x e')
    Just tv -> do
      e'' <- coage env ("na atribuição a '" ++ x ++ "'") tv te e'
      return (Atrib x e'')

checkCmd env (Leitura x) = do
  when (buscaVar x (tabLocal env) == Nothing) $
    erro env ("variável '" ++ x ++ "' não declarada")
  return (Leitura x)

checkCmd env (Imp e) = do
  (t, e') <- checkExpr env e
  when (t == Just TVoid) $
    erro env "não é possível imprimir uma expressão do tipo void"
  return (Imp e')

checkCmd env (Ret Nothing) = do
  when (tipoRetorno env /= TVoid) $
    erro env ("return sem valor em função do tipo " ++ nomeTipo (tipoRetorno env))
  return (Ret Nothing)

checkCmd env (Ret (Just e)) = do
  (t, e') <- checkExpr env e
  if tipoRetorno env == TVoid
    then do
      erro env "função void não pode retornar valor"
      return (Ret (Just e'))
    else do
      e'' <- coage env "no retorno da função" (tipoRetorno env) t e'
      return (Ret (Just e''))

checkCmd env (Proc f args) = do
  (_, args') <- checkChamada env f args
  return (Proc f args')

-- ===========================================================================
-- 8. Duplicidades
-- ===========================================================================

-- Para cada nome já visto que aparece de novo, emite um erro.
duplicados :: [Id] -> [Id]
duplicados = go []
  where
    go _ [] = []
    go vistos (x:xs)
      | x `elem` vistos = x : go vistos xs
      | otherwise       = go (x : vistos) xs

checkFuncoesDuplicadas :: [Funcao] -> Result ()
checkFuncoesDuplicadas fs =
  mapM_ (\f -> errorMsg ("função '" ++ f ++ "' declarada mais de uma vez"))
        (duplicados [ f | (f :->: _) <- fs ])

checkVarsDuplicadas :: Id -> [Var] -> Result ()
checkVarsDuplicadas nome vs =
  mapM_ (\x -> errorMsg ("[" ++ nome ++ "] variável '" ++ x
                         ++ "' declarada mais de uma vez"))
        (duplicados [ x | (x :#: _) <- vs ])

-- ===========================================================================
-- 9. Programa completo
-- ===========================================================================

checkFuncao :: [Funcao] -> (Id, [Var], Bloco) -> Result (Id, [Var], Bloco)
checkFuncao global (nome, vars, bloco) = do
  checkVarsDuplicadas nome vars
  let tret = case buscaFuncao nome global of
               Just (_, t) -> t
               Nothing     -> TVoid        -- não ocorre: toda função está na tabela
      env  = Env { nomeFunc = nome, tabGlobal = global
                 , tabLocal = vars, tipoRetorno = tret }
  bloco' <- checkBloco env bloco
  return (nome, vars, bloco')

checkPrograma :: Programa -> Result Programa
checkPrograma (Prog funcs corpos varsMain blocoMain) = do
  checkFuncoesDuplicadas funcs
  corpos' <- mapM (checkFuncao funcs) corpos
  checkVarsDuplicadas "principal" varsMain
  let envMain = Env { nomeFunc = "principal", tabGlobal = funcs
                    , tabLocal = varsMain, tipoRetorno = TVoid }
  blocoMain' <- checkBloco envMain blocoMain
  return (Prog funcs corpos' varsMain blocoMain')
