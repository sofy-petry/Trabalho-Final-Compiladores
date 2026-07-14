module Bytecode where

import Control.Monad.State
import AST
import qualified Data.Map as M

novoLabel :: State Int String 
novoLabel = do 
  n <- get
  put (n + 1)
  return ("L" ++ show n) 

-- 1: Utilitários de Mapeamento da JVM  ------------------------------

type TabelaJVM = M.Map String (Tipo, Int)
type TabelaFunc = M.Map String Tipo

-- Gerador Central de Prefixos para Instruções de Memória
getPrefixo :: Tipo -> String
getPrefixo TInt = "i"
getPrefixo TDouble = "d"
getPrefixo TString = "a"

-- Gerador Central de Assinaturas da JVM
getAssinatura :: Tipo -> String
getAssinatura TInt = "I"
getAssinatura TDouble = "D"
getAssinatura TString = "Ljava/lang/String;"
getAssinatura TVoid = "V"

-- Gera instrução para carregar constantes na pilha
genInt :: Int -> String
genInt i = "\tldc " ++ show i ++ "\n"

genDouble :: Double -> String
genDouble d = "\tldc2_w " ++ show d ++ "\n"

genString :: String -> String
genString s = "\tldc \"" ++ s ++ "\"\n"

-- Mapeia o tipo e a operação matemática
genOp :: Tipo -> String -> String
genOp t op 
    | t == TInt || t == TDouble = "\t" ++ getPrefixo t ++ op ++ "\n"
    | otherwise = error ("Operacao " ++ op ++ " nao suportada para o tipo " ++ show t)

-- Mapeia a instrução de comparação e salto baseada no tipo para o genExprR
genRel :: Tipo -> Tipo -> String -> String -> String
genRel TInt TInt label op = "\tif_icmp" ++ op ++ " " ++ label ++ "\n"
genRel TDouble TDouble label op = "\tdcmpg\n\tif" ++ op ++ " " ++ label ++ "\n"
genRel TString TString label "eq" = "\tif_acmpeq " ++ label ++ "\n"
genRel TString TString label "ne" = "\tif_acmpne " ++ label ++ "\n"
genRel t1 t2 _ _ = error ("Comparacao nao suportada para os tipos: " ++ show t1 ++ " e " ++ show t2)


-- 2: Expressões Aritméticas (A Máquina de Pilha) ------------------------------------

genExpr :: String -> TabelaJVM -> TabelaFunc -> Expr -> State Int (Tipo, String)

-- Casos base: constantes
genExpr c tab fun (Const (CInt i)) = return (TInt, genInt i)
genExpr c tab fun (Const (CDouble d)) = return (TDouble, genDouble d)
genExpr c tab fun (Lit s) = return (TString, genString s)

genExpr c tab fun (IdVar varId) = do 
  let Just (tipo, slot) = M.lookup varId tab
  return (tipo, "\t" ++ getPrefixo tipo ++ "load " ++ show slot ++ "\n")

-- Operações matemáticas 
genExpr c tab fun (Add e1 e2) = do 
    (t1, e1') <- genExpr c tab fun e1
    (t2, e2') <- genExpr c tab fun e2
    return (t1, e1' ++ e2' ++ genOp t1 "add")

genExpr c tab fun (Sub e1 e2) = do 
    (t1, e1') <- genExpr c tab fun e1
    (t2, e2') <- genExpr c tab fun e2
    return (t1, e1' ++ e2' ++ genOp t1 "sub")

genExpr c tab fun (Mul e1 e2) = do 
    (t1, e1') <- genExpr c tab fun e1
    (t2, e2') <- genExpr c tab fun e2
    return (t1, e1' ++ e2' ++ genOp t1 "mul")

genExpr c tab fun (Div e1 e2) = do 
    (t1, e1') <- genExpr c tab fun e1
    (t2, e2') <- genExpr c tab fun e2
    return (t1, e1' ++ e2' ++ genOp t1 "div")

-- Coerções
genExpr c tab fun (IntDouble e) = do 
    (t, e') <- genExpr c tab fun e
    return (TDouble, e' ++ "\ti2d\n")

genExpr c tab fun (DoubleInt e) = do 
    (t, e') <- genExpr c tab fun e
    return (TInt, e' ++ "\td2i\n")

-- Chamada de funções 
genExpr c tab fun (Chamada nome args) = do
    resultados <- mapM (genExpr c tab fun) args
    let tipos = map fst resultados
    let codigos = concatMap snd resultados
    
    let sigParams = concatMap getAssinatura tipos
    let tipoRetorno = case M.lookup nome fun of
            Just t -> t
            Nothing -> error ("Funcao " ++ nome ++ " nao declarada!")
            
    let sigRet = getAssinatura tipoRetorno
    let invocacao = "\tinvokestatic " ++ c ++ "/" ++ nome ++ "(" ++ sigParams ++ ")" ++ sigRet ++ "\n"

    return (tipoRetorno, codigos ++ invocacao)

genExpr _ _ _ expr = do {error ("Nao sei o que fazer com a expressao: " ++ show expr)}


-- 3: Expressões Relacionais e Lógicas

genExprR :: String -> TabelaJVM -> TabelaFunc -> String -> String -> ExprR -> State Int String
genExprR c tab fun v f (Req e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2,e2') <- genExpr c tab fun e2; return (e1' ++ e2' ++ genRel t1 t2 v "eq" ++ "\tgoto " ++ f ++ "\n")}
genExprR c tab fun v f (Rdif e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2,e2') <- genExpr c tab fun e2; return (e1' ++ e2' ++ genRel t1 t2 v "ne" ++ "\tgoto " ++ f ++ "\n")}
genExprR c tab fun v f (Rlt e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2,e2') <- genExpr c tab fun e2; return (e1' ++ e2' ++ genRel t1 t2 v "lt" ++ "\tgoto " ++ f ++ "\n")}
genExprR c tab fun v f (Rgt e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2,e2') <- genExpr c tab fun e2; return (e1' ++ e2' ++ genRel t1 t2 v "gt" ++ "\tgoto " ++ f ++ "\n")}
genExprR c tab fun v f (Rle e1 e2) = do {(t1, e1' ) <- genExpr c tab fun e1; (t2,e2') <- genExpr c tab fun e2; return (e1' ++ e2' ++ genRel t1 t2 v "le" ++ "\tgoto " ++ f ++ "\n")}
genExprR c tab fun v f (Rge e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2,e2') <- genExpr c tab fun e2; return (e1' ++ e2' ++ genRel t1 t2 v "ge" ++ "\tgoto " ++ f ++ "\n")}

genExprL :: String -> TabelaJVM -> TabelaFunc -> String -> String -> ExprL -> State Int String
genExprL c tab fun v f (And e1 e2) = do {l1 <- novoLabel; e1' <- genExprL c tab fun l1 f e1; e2' <- genExprL c tab fun v f e2; return (e1' ++ l1 ++ ":\n" ++ e2')}
genExprL c tab fun v f (Or e1 e2) = do {l1 <- novoLabel; e1' <- genExprL c tab fun v l1 e1; e2' <- genExprL c tab fun v f e2; return (e1' ++ l1 ++ ":\n" ++ e2')}
genExprL c tab fun v f (Not e) = genExprL c tab fun f v e
genExprL c tab fun v f (Rel r) = genExprR c tab fun v f r

-- 4: Comandos (O Corpo do Código) --------------------------------------------

genCmd :: String -> TabelaJVM -> TabelaFunc -> Comando -> State Int String

genCmd c tab fun (While e b) = do {li <- novoLabel; lv <- novoLabel; lf <- novoLabel; e' <- genExprL c tab fun lv lf e; b' <- genBloco c tab fun b; return (li ++ ":\n" ++ e' ++ lv ++ ":\n" ++ b' ++ "\tgoto " ++ li ++ "\n" ++ lf ++ ":\n")}
genCmd c tab fun (If e b1 b2) = do {lv <- novoLabel; lf <- novoLabel; lfim <- novoLabel; e' <- genExprL c tab fun lv lf e; b1' <- genBloco c tab fun b1; b2' <- genBloco c tab fun b2; return (e' ++ lv ++ ":\n" ++ b1' ++ "\tgoto " ++ lfim ++ "\n" ++ lf ++ ":\n" ++ b2' ++ lfim ++ ":\n")}

genCmd c tab fun (Atrib varId expr) = do 
    (_, e') <- genExpr c tab fun expr
    let Just (tipo, slot) = M.lookup varId tab
    return (e' ++ "\t" ++ getPrefixo tipo ++ "store " ++ show slot ++ "\n")

genCmd c tab fun (Imp expr) = do 
    (tipo, e') <- genExpr c tab fun expr
    return ("\tgetstatic java/lang/System/out Ljava/io/PrintStream;\n" ++ e' ++ "\tinvokevirtual java/io/PrintStream/print(" ++ getAssinatura tipo ++ ")V\n")

genCmd c tab fun (Ret (Just expr)) = do 
  (tipo, e') <- genExpr c tab fun expr
  return (e' ++ "\t" ++ getPrefixo tipo ++ "return\n")
genCmd _ _ _ (Ret Nothing) = return "\treturn\n"

genCmd c tab fun (Leitura varId) = do 
    let Just (tipo, slot) = M.lookup varId tab
    let scanMethod = case tipo of {
            TInt -> "nextInt()I"; 
            TDouble -> "nextDouble()D"; 
        }
    return ( "\tnew java/util/Scanner\n\tdup\n\tgetstatic java/lang/System/in Ljava/io/InputStream;\n\tinvokespecial java/util/Scanner/<init>(Ljava/io/InputStream;)V\n\tinvokevirtual java/util/Scanner/" ++ scanMethod ++ "\n\t" ++ getPrefixo tipo ++ "store " ++ show slot ++ "\n" )

-- Comando Proc (Procedimento / Chamada de função isolada) 
genCmd c tab fun (Proc nome args) = do 
    resultados <- mapM (genExpr c tab fun) args
    let tipos = map fst resultados
    let codigos = concatMap snd resultados
    let sigParams = concatMap getAssinatura tipos
    
    return (codigos ++ "\tinvokestatic " ++ c ++ "/" ++ nome ++ "(" ++ sigParams ++ ")V\n")

-- 5: Escopo Local e Alocação de Memória ----------------------------------------------

genBloco :: String -> TabelaJVM -> TabelaFunc -> Bloco -> State Int String
genBloco c tab fun comandos = do {listaDeTextos <- mapM (genCmd c tab fun) comandos; return (concat listaDeTextos)}

alocarVars :: [Var] -> Int -> TabelaJVM
alocarVars [] _ = M.empty
alocarVars ((idVar :#: (tipo, _)) : xs) slotAtual = 
    let 
        proximoSlot = if tipo == TDouble then slotAtual + 2 else slotAtual + 1
        tabelaRestante = alocarVars xs proximoSlot
    in 
        M.insert idVar (tipo, slotAtual) tabelaRestante


-- 6: Funções, Cabeçalhos e o Programa Final  ----------------------------------------------

buscaAssinatura :: Id -> [Funcao] -> ([Var], Tipo)
buscaAssinatura n [] = error ("Funcao " ++ n ++ " nao declarada na AST!")
buscaAssinatura n ((nome :->: ass):xs) = if n == nome then ass else buscaAssinatura n xs

genCab :: String -> State Int String
genCab nome = return (".class public " ++ nome ++ "\n.super java/lang/Object\n\n.method public <init>()V\n\taload_0\n\tinvokenonvirtual java/lang/Object/<init>()V\n\treturn\n.end method\n\n")

genMainCab :: Int -> Int -> State Int String
genMainCab s l = return (".method public static main([Ljava/lang/String;)V\n\t.limit stack " ++ show s ++ "\n\t.limit locals " ++ show l ++ "\n\n")

genFunc :: String -> [Funcao] -> TabelaFunc -> (Id, [Var], Bloco) -> State Int String
genFunc nomeClasse declaracoes tabFuncoes (nomeFunc, varsLocais, comandos) = do
    let (params, tipoRetorno) = buscaAssinatura nomeFunc declaracoes
    
    let sigParams = concatMap (\(_ :#: (t, _)) -> getAssinatura t) params
    let sigRet = getAssinatura tipoRetorno
    
    let nomesParams = map (\(n :#: _) -> n) params
    let apenasLocais = filter (\(n :#: _) -> not (n `elem` nomesParams)) varsLocais
    
    let tabVars = alocarVars (params ++ apenasLocais) 0

    blocoStr <- genBloco nomeClasse tabVars tabFuncoes comandos
    
    let limLocals = (M.size tabVars) * 2 + 1
    return $ ".method public static " ++ nomeFunc ++ "(" ++ sigParams ++ ")" ++ sigRet ++ "\n" ++
             "\t.limit stack 100\n" ++
             "\t.limit locals " ++ show limLocals ++ "\n" ++
             blocoStr ++
             (if tipoRetorno == TVoid then "\treturn\n" else "") ++
             ".end method\n\n"

genProg :: String -> Programa -> State Int String
genProg nomeClasse (Prog funcs_declaradas corpos_funcoes vars_globais bloco_princ) = do
    cabecalho <- genCab nomeClasse
    
    let extraiAssinatura (nome :->: (_, tipoRet)) = (nome, tipoRet)
    let tabFuncoes = M.fromList (map extraiAssinatura funcs_declaradas)
    
    textosFuncoes <- mapM (genFunc nomeClasse funcs_declaradas tabFuncoes) corpos_funcoes
    
    let tabMain = alocarVars vars_globais 1 
    blocoMain' <- genBloco nomeClasse tabMain tabFuncoes bloco_princ
    let limiteLocais = (M.size tabMain) * 2 + 1 
    mainCab <- genMainCab 100 limiteLocais
    
    return (cabecalho ++ concat textosFuncoes ++ mainCab ++ blocoMain' ++ "\treturn\n.end method\n")

gerar :: String -> Programa -> String
gerar nome p = fst $ runState (genProg nome p) 0