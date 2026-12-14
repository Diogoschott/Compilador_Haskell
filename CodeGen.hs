module CodeGen (gerar) where

-- ===========================================================================
-- Etapa 3: geração de código Jasmin (assembly da JVM)
--
-- Entrada : a AST JÁ VERIFICADA pelo Semantico (com IntDouble / DoubleInt
--           inseridos). Por isso aqui quase não há checagens: confiamos que
--           variáveis existem, tipos batem, nº de parâmetros está certo etc.
-- Saída   : uma String com o arquivo .j inteiro.
--
-- Convenção dos parâmetros que aparecem em quase toda função (igual ao
-- esqueleto do professor):
--   c   : nome da classe (usado em invokestatic e no campo do Scanner)
--   tab : tabela de símbolos LOCAL, já com o índice de cada variável
--   fun : tabela de símbolos GLOBAL (assinaturas das funções)
--
-- A mônada State Int só serve para numerar os rótulos: l0, l1, l2, ...
-- ===========================================================================

import Control.Monad.State
import AST
import Numeric (showFFloat)

-- ===========================================================================
-- 1. Rótulos
-- ===========================================================================

novoLabel :: State Int String
novoLabel = do { n <- get; put (n + 1); return ("l" ++ show n) }

-- ===========================================================================
-- 2. Tabelas: índices das variáveis locais e consultas
-- ===========================================================================

-- Na JVM cada variável local ocupa uma "posição" (slot). double ocupa 2.
tamanho :: Tipo -> Int
tamanho TDouble = 2
tamanho _       = 1

-- Dá a cada variável o seu índice, começando em n.
-- Devolve a tabela nova e o próximo índice livre (= .limit locals).
--   Funções: começam em 0 (os parâmetros vêm primeiro na lista).
--   main   : começa em 1, porque o slot 0 é o String[] args.
indices :: Int -> [Var] -> ([Var], Int)
indices n [] = ([], n)
indices n ((x :#: (t, _)) : vs) =
  let (vs', n') = indices (n + tamanho t) vs
  in  ((x :#: (t, n)) : vs', n')

buscaVar :: Id -> [Var] -> (Tipo, Int)
buscaVar x tab =
  case [ (t, i) | (y :#: (t, i)) <- tab, y == x ] of
    (v:_) -> v
    []    -> error ("CodeGen: variável " ++ x ++ " não encontrada")

buscaFuncao :: Id -> [Funcao] -> ([Var], Tipo)
buscaFuncao f fun =
  case [ (ps, t) | (g :->: (ps, t)) <- fun, g == f ] of
    (v:_) -> v
    []    -> error ("CodeGen: função " ++ f ++ " não encontrada")

-- ===========================================================================
-- 3. Descritores de tipo da JVM
-- ===========================================================================

descTipo :: Tipo -> String
descTipo TInt    = "I"
descTipo TDouble = "D"
descTipo TString = "Ljava/lang/String;"
descTipo TVoid   = "V"

-- int f(int a, double b)  ->  (ID)I
descFuncao :: [Var] -> Tipo -> String
descFuncao ps t = "(" ++ concatMap (\(_ :#: (tp, _)) -> descTipo tp) ps ++ ")" ++ descTipo t

-- Prefixo das instruções tipadas: iload/dload/aload, iadd/dadd, ireturn...
prefixo :: Tipo -> String
prefixo TInt    = "i"
prefixo TDouble = "d"
prefixo _       = "a"      -- string é referência

-- ===========================================================================
-- 4. Instruções "folha"
-- ===========================================================================

-- Constante inteira com a menor instrução possível.
genInt :: Int -> String
genInt n
  | n == -1                    = "\ticonst_m1\n"
  | n >= 0 && n <= 5           = "\ticonst_" ++ show n ++ "\n"
  | n >= -128 && n <= 127      = "\tbipush " ++ show n ++ "\n"
  | n >= -32768 && n <= 32767  = "\tsipush " ++ show n ++ "\n"
  | otherwise                  = "\tldc " ++ show n ++ "\n"

genDouble :: Double -> String
genDouble 0 = "\tdconst_0\n"
genDouble 1 = "\tdconst_1\n"
-- showFFloat escreve 0.01 como "0.01" (show daria "1.0e-2", que nem todo
-- montador Jasmin aceita).
genDouble d = "\tldc2_w " ++ showFFloat Nothing d "" ++ "\n"

-- O Lexer hoje guarda a string COM as aspas ("oi"); se um dia tirarem as
-- aspas no Lexer, esta função coloca de volta. Funciona nos dois casos.
genString :: String -> String
genString s@('"':_) = "\tldc " ++ s ++ "\n"
genString s         = "\tldc " ++ show s ++ "\n"

-- genOp TInt "add" = iadd ; genOp TDouble "mul" = dmul ...
genOp :: Tipo -> String -> String
genOp t op = "\t" ++ prefixo t ++ op ++ "\n"

genLoad, genStore :: Tipo -> Int -> String
genLoad  t i = "\t" ++ prefixo t ++ "load "  ++ show i ++ "\n"
genStore t i = "\t" ++ prefixo t ++ "store " ++ show i ++ "\n"

-- ===========================================================================
-- 5. Expressões aritméticas
--    Devolvem (tipo, código). O código deixa o valor no topo da pilha.
-- ===========================================================================

genExpr :: String -> [Var] -> [Funcao] -> Expr -> State Int (Tipo, String)
genExpr _ _ _ (Const (CInt i))    = return (TInt, genInt i)
genExpr _ _ _ (Const (CDouble d)) = return (TDouble, genDouble d)
genExpr _ _ _ (Lit s)             = return (TString, genString s)

genExpr _ tab _ (IdVar x) = do
  let (t, i) = buscaVar x tab
  return (t, genLoad t i)

genExpr c tab fun (Add e1 e2) = genBin c tab fun "add" e1 e2
genExpr c tab fun (Sub e1 e2) = genBin c tab fun "sub" e1 e2
genExpr c tab fun (Mul e1 e2) = genBin c tab fun "mul" e1 e2
genExpr c tab fun (Div e1 e2) = genBin c tab fun "div" e1 e2

genExpr c tab fun (Neg e) = do
  (t, e') <- genExpr c tab fun e
  return (t, e' ++ genOp t "neg")

-- Conversões inseridas pelo Semantico
genExpr c tab fun (IntDouble e) = do
  (_, e') <- genExpr c tab fun e
  return (TDouble, e' ++ "\ti2d\n")
genExpr c tab fun (DoubleInt e) = do
  (_, e') <- genExpr c tab fun e
  return (TInt, e' ++ "\td2i\n")

genExpr c tab fun (Chamada f args) = genChamada c tab fun f args

-- Empilha e1, empilha e2, aplica a operação.
-- Depois do Semantico os dois lados têm o mesmo tipo, então basta t1.
genBin :: String -> [Var] -> [Funcao] -> String -> Expr -> Expr
       -> State Int (Tipo, String)
genBin c tab fun op e1 e2 = do
  (t1, e1') <- genExpr c tab fun e1
  (_,  e2') <- genExpr c tab fun e2
  return (t1, e1' ++ e2' ++ genOp t1 op)

-- Empilha os argumentos na ordem e chama o método estático da classe.
genChamada :: String -> [Var] -> [Funcao] -> Id -> [Expr]
           -> State Int (Tipo, String)
genChamada c tab fun f args = do
  args' <- mapM (genExpr c tab fun) args
  let (ps, t) = buscaFuncao f fun
  return (t, concatMap snd args'
             ++ "\tinvokestatic " ++ c ++ "/" ++ f ++ descFuncao ps t ++ "\n")

-- ===========================================================================
-- 6. Expressões relacionais e lógicas (código de "desvio")
--    Não produzem valor na pilha: saltam para v se verdadeiro, f se falso.
-- ===========================================================================

-- Compara os dois valores do topo e salta para v se a condição valer.
--   int    : if_icmpXX v
--   double : dcmpg (deixa -1/0/1) e depois ifXX v
--   string : compareTo (deixa <0/0/>0) e depois ifXX v
genRel :: Tipo -> Tipo -> String -> String -> String
genRel TInt    _ v op = "\tif_icmp" ++ op ++ " " ++ v ++ "\n"
genRel TDouble _ v op = "\tdcmpg\n\tif" ++ op ++ " " ++ v ++ "\n"
genRel _       _ v op = "\tinvokevirtual java/lang/String/compareTo(Ljava/lang/String;)I\n"
                        ++ "\tif" ++ op ++ " " ++ v ++ "\n"

genExprR :: String -> [Var] -> [Funcao] -> String -> String -> ExprR
         -> State Int String
genExprR c tab fun v f (Req  e1 e2) = genR c tab fun v f "eq" e1 e2
genExprR c tab fun v f (Rdif e1 e2) = genR c tab fun v f "ne" e1 e2
genExprR c tab fun v f (Rlt  e1 e2) = genR c tab fun v f "lt" e1 e2
genExprR c tab fun v f (Rgt  e1 e2) = genR c tab fun v f "gt" e1 e2
genExprR c tab fun v f (Rle  e1 e2) = genR c tab fun v f "le" e1 e2
genExprR c tab fun v f (Rge  e1 e2) = genR c tab fun v f "ge" e1 e2

genR :: String -> [Var] -> [Funcao] -> String -> String -> String -> Expr -> Expr
     -> State Int String
genR c tab fun v f op e1 e2 = do
  (t1, e1') <- genExpr c tab fun e1
  (t2, e2') <- genExpr c tab fun e2
  return (e1' ++ e2' ++ genRel t1 t2 v op ++ "\tgoto " ++ f ++ "\n")

genExprL :: String -> [Var] -> [Funcao] -> String -> String -> ExprL
         -> State Int String
-- e1 && e2: se e1 for falso já vai para f; se verdadeiro, testa e2 (em l1)
genExprL c tab fun v f (And e1 e2) = do
  l1  <- novoLabel
  e1' <- genExprL c tab fun l1 f e1
  e2' <- genExprL c tab fun v f e2
  return (e1' ++ l1 ++ ":\n" ++ e2')
-- e1 || e2: se e1 for verdadeiro já vai para v; se falso, testa e2 (em l1)
genExprL c tab fun v f (Or e1 e2) = do
  l1  <- novoLabel
  e1' <- genExprL c tab fun v l1 e1
  e2' <- genExprL c tab fun v f e2
  return (e1' ++ l1 ++ ":\n" ++ e2')
-- !e: basta trocar os destinos
genExprL c tab fun v f (Not e) = genExprL c tab fun f v e
genExprL c tab fun v f (Rel r) = genExprR c tab fun v f r

-- ===========================================================================
-- 7. Comandos
-- ===========================================================================

genBloco :: String -> [Var] -> [Funcao] -> Bloco -> State Int String
genBloco c tab fun b = do
  cs <- mapM (genCmd c tab fun) b
  return (concat cs)

genCmd :: String -> [Var] -> [Funcao] -> Comando -> State Int String

genCmd c tab fun (If e b1 b2) = do
  lv   <- novoLabel
  lf   <- novoLabel
  lfim <- novoLabel
  e'   <- genExprL c tab fun lv lf e
  b1'  <- genBloco c tab fun b1
  b2'  <- genBloco c tab fun b2
  return (e' ++ lv ++ ":\n" ++ b1' ++ "\tgoto " ++ lfim ++ "\n"
             ++ lf ++ ":\n" ++ b2' ++ lfim ++ ":\n")

genCmd c tab fun (While e b) = do
  li <- novoLabel
  lv <- novoLabel
  lf <- novoLabel
  e' <- genExprL c tab fun lv lf e
  b' <- genBloco c tab fun b
  return (li ++ ":\n" ++ e' ++ lv ++ ":\n" ++ b' ++ "\tgoto " ++ li ++ "\n" ++ lf ++ ":\n")

genCmd c tab fun (DoWhile b e) = do
  li <- novoLabel
  lf <- novoLabel
  b' <- genBloco c tab fun b
  e' <- genExprL c tab fun li lf e
  return (li ++ ":\n" ++ b' ++ e' ++ lf ++ ":\n")


genCmd c tab fun (Atrib x e) = do
  (_, e') <- genExpr c tab fun e
  let (t, i) = buscaVar x tab
  return (e' ++ genStore t i)

-- System.out.println(valor): empilha o PrintStream ANTES do valor.
genCmd c tab fun (Imp e) = do
  (t, e') <- genExpr c tab fun e
  return ("\tgetstatic java/lang/System/out Ljava/io/PrintStream;\n" ++ e'
          ++ "\tinvokevirtual java/io/PrintStream/println(" ++ descTipo t ++ ")V\n")

-- Usa o Scanner guardado no campo estático "sc" da classe (ver genCab).
genCmd c tab _ (Leitura x) = do
  let (t, i) = buscaVar x tab
      metodo = case t of
                 TInt    -> "nextInt()I"
                 TDouble -> "nextDouble()D"
                 _       -> "next()Ljava/lang/String;"
  return ("\tgetstatic " ++ c ++ "/sc Ljava/util/Scanner;\n"
          ++ "\tinvokevirtual java/util/Scanner/" ++ metodo ++ "\n"
          ++ genStore t i)

genCmd _ _ _ (Ret Nothing) = return "\treturn\n"
genCmd c tab fun (Ret (Just e)) = do
  (t, e') <- genExpr c tab fun e
  return (e' ++ genOp t "return")

-- Chamada como comando: se a função devolve algo, o valor sobra na pilha
-- e precisa ser descartado (pop para int/string, pop2 para double).
genCmd c tab fun (Proc f args) = do
  (t, code) <- genChamada c tab fun f args
  let descarte = case t of
                   TVoid   -> ""
                   TDouble -> "\tpop2\n"
                   _       -> "\tpop\n"
  return (code ++ descarte)

-- ===========================================================================
-- 8. Cabeçalhos, funções e programa
-- ===========================================================================

limiteStack :: Int
limiteStack = 100     -- folga generosa; a JVM só exige que seja >= o necessário

-- Cabeçalho da classe + construtor padrão + campo/inicialização do Scanner.
genCab :: String -> State Int String
genCab nome = return (".class public " ++ nome ++
  "\n.super java/lang/Object\n\n" ++
  ".field private static sc Ljava/util/Scanner;\n\n" ++
  ".method public <init>()V\n\taload_0\n\tinvokenonvirtual java/lang/Object/<init>()V\n\treturn\n.end method\n\n" ++
  ".method static <clinit>()V\n\t.limit stack 3\n" ++
  "\tnew java/util/Scanner\n\tdup\n\tgetstatic java/lang/System/in Ljava/io/InputStream;\n" ++
  "\tinvokespecial java/util/Scanner/<init>(Ljava/io/InputStream;)V\n" ++
  "\tputstatic " ++ nome ++ "/sc Ljava/util/Scanner;\n\treturn\n.end method\n\n")

genMainCab :: Int -> Int -> State Int String
genMainCab s l = return (".method public static main([Ljava/lang/String;)V" ++
                         "\n\t.limit stack " ++ show s ++
                         "\n\t.limit locals " ++ show l ++ "\n\n")

-- Retorno "de segurança" no fim do método, caso o programador não tenha
-- escrito return em todos os caminhos (a JVM não aceita "cair" do fim).
retornoPadrao :: Tipo -> String
retornoPadrao TVoid   = "\treturn\n"
retornoPadrao TInt    = "\ticonst_0\n\tireturn\n"
retornoPadrao TDouble = "\tdconst_0\n\tdreturn\n"
retornoPadrao TString = "\taconst_null\n\tareturn\n"

genFuncao :: String -> [Funcao] -> (Id, [Var], Bloco) -> State Int String
genFuncao c fun (nome, vars, bloco) = do
  let (ps, t)     = buscaFuncao nome fun
      (tab, nloc) = indices 0 vars           -- parâmetros vêm primeiro
  b' <- genBloco c tab fun bloco
  return (".method public static " ++ nome ++ descFuncao ps t ++
          "\n\t.limit stack " ++ show limiteStack ++
          "\n\t.limit locals " ++ show nloc ++ "\n\n" ++
          b' ++ retornoPadrao t ++ ".end method\n\n")

genProg :: String -> Programa -> State Int String
genProg nome (Prog fun corpos varsMain blocoMain) = do
  cab <- genCab nome
  fs  <- mapM (genFuncao nome fun) corpos
  let (tab, nloc) = indices 1 varsMain       -- slot 0 = String[] args
  mcab <- genMainCab limiteStack nloc
  b'   <- genBloco nome tab fun blocoMain
  return (cab ++ concat fs ++ mcab ++ b' ++ "\treturn\n.end method\n")

gerar :: String -> Programa -> String
gerar nome p = fst $ runState (genProg nome p) 0
