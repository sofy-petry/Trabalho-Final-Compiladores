module Semantic (checkPrograma, Result (..)) where

import AST
import Data.Map qualified as M

-- | Estrutura de dados fornecida para o resultado da análise
data Result a = Result (Bool, String, a) deriving (Show)

instance Functor Result where
  fmap f (Result (b, s, a)) = Result (b, s, f a)

instance Applicative Result where
  pure a = Result (False, "", a)
  Result (b1, s1, f) <*> Result (b2, s2, x) = Result (b1 || b2, s1 <> s2, f x)

instance Monad Result where
  Result (b, s, a) >>= f = let Result (b', s', a') = f a in Result (b || b', s ++ s', a')

errorMsg :: String -> Result ()
errorMsg s = Result (True, "Erro: " ++ s ++ "\n", ())

warningMsg :: String -> Result ()
warningMsg s = Result (False, "Advertencia: " ++ s ++ "\n", ())

-------------------------------------------------------------------------------
-- Tabelas de Símbolos
-------------------------------------------------------------------------------
type TabelaVar = M.Map String Tipo

type TabelaFunc = M.Map String ([Tipo], Tipo)

-------------------------------------------------------------------------------
-- Função Principal
-------------------------------------------------------------------------------
checkPrograma :: Programa -> Result Programa
checkPrograma (Prog funcs_declaradas corpos_funcoes vars_globais bloco_princ) = do
  envF <- buildFuncEnv funcs_declaradas
  envG <- buildVarEnv "no escopo global" vars_globais M.empty
  funcsDecoradas <- checkTodasFuncoes corpos_funcoes envF envG
  blocoPrincDecorado <- checkBloco "no bloco principal" bloco_princ envF envG TVoid
  return (Prog funcs_declaradas funcsDecoradas vars_globais blocoPrincDecorado)

-------------------------------------------------------------------------------
-- Construção de Ambientes (Monádicos)
-------------------------------------------------------------------------------
buildFuncEnv :: [Funcao] -> Result TabelaFunc
buildFuncEnv [] = return M.empty
buildFuncEnv ((idFunc :->: (params, tRet)) : xs) = do
  env <- buildFuncEnv xs
  let tiposParams = map (\(_ :#: (t, _)) -> t) params
  if M.member idFunc env
    then do
      errorMsg ("na declaração da função " ++ idFunc ++ " -> Função multiplamente declarada: " ++ idFunc)
      return env
    else return (M.insert idFunc (tiposParams, tRet) env)

buildVarEnv :: String -> [Var] -> TabelaVar -> Result TabelaVar
buildVarEnv _ [] env = return env
buildVarEnv ctx ((idVar :#: (tipo, _)) : xs) env = do
  envRes <- buildVarEnv ctx xs env
  if M.member idVar envRes
    then do
      errorMsg (ctx ++ " -> Variável multiplamente declarada: " ++ idVar)
      return envRes
    else return (M.insert idVar tipo envRes)

-------------------------------------------------------------------------------
-- Checagem de Expressões
-------------------------------------------------------------------------------
checkExpr :: String -> Expr -> TabelaFunc -> TabelaVar -> Result (Expr, Tipo)
checkExpr _ (Const (CInt v)) _ _ = return (Const (CInt v), TInt)
checkExpr _ (Const (CDouble v)) _ _ = return (Const (CDouble v), TDouble)
checkExpr _ (Lit s) _ _ = return (Lit s, TString)
checkExpr ctx (IdVar v) _ envV =
  case M.lookup v envV of
    Just t -> return (IdVar v, t)
    Nothing -> do
      errorMsg (ctx ++ " -> Uso de variável não declarada: " ++ v)
      return (IdVar v, TInt)
checkExpr ctx (Neg e) envF envV = do
  (e', t) <- checkExpr ctx e envF envV
  if t == TInt || t == TDouble
    then return (Neg e', t)
    else do
      errorMsg (ctx ++ " -> Operador unário '-' aplicado a tipo inválido.")
      return (Neg e', t)
checkExpr ctx (Add e1 e2) envF envV = checkExprBinario ctx Add e1 e2 envF envV "adição" 
checkExpr ctx (Sub e1 e2) envF envV = checkExprBinario ctx Sub e1 e2 envF envV "subtração"
checkExpr ctx (Mul e1 e2) envF envV = checkExprBinario ctx Mul e1 e2 envF envV "multiplicação"
checkExpr ctx (Div e1 e2) envF envV = checkExprBinario ctx Div e1 e2 envF envV "divisão"
checkExpr ctx (Chamada idF args) envF envV =
  case M.lookup idF envF of
    Nothing -> do
      errorMsg (ctx ++ " -> Chamada de função não declarada: " ++ idF)
      return (Chamada idF args, TInt)
    Just (tiposFormais, tRet) ->
      if length args /= length tiposFormais
        then do
          errorMsg (ctx ++ " -> Número errado de parâmetros na chamada de: " ++ idF)
          return (Chamada idF args, tRet)
        else do
          -- Analisa todos os argumentos sequencialmente na mônada
          checkedArgs <- mapM (\e -> checkExpr ctx e envF envV) args
          let argsDecorados = map fst checkedArgs
              tiposReais = map snd checkedArgs
          argsFinais <- aplicarCoercoesParams ctx argsDecorados tiposReais tiposFormais
          return (Chamada idF argsFinais, tRet)
checkExpr ctx e _ _ = do
  errorMsg (ctx ++ " -> Expressão desconhecida ou não suportada.")
  return (e, TInt)

-------------------------------------------------------------------------------
-- Auxiliares de Expressões (Coerções)
-------------------------------------------------------------------------------
checkExprBinario :: String -> (Expr -> Expr -> Expr) -> Expr -> Expr -> TabelaFunc -> TabelaVar -> String -> Result (Expr, Tipo)
checkExprBinario ctx construtor e1 e2 envF envV opNome = do
  (e1', t1) <- checkExpr ctx e1 envF envV
  (e2', t2) <- checkExpr ctx e2 envF envV
  case (t1, t2) of
    (TInt, TInt) -> return (construtor e1' e2', TInt)
    (TDouble, TDouble) -> return (construtor e1' e2', TDouble)
    (TInt, TDouble) -> return (construtor (IntDouble e1') e2', TDouble)
    (TDouble, TInt) -> return (construtor e1' (IntDouble e2'), TDouble)
    _ -> do
      errorMsg (ctx ++ " -> Tipos incompatíveis na operação de " ++ opNome)
      return (construtor e1' e2', TInt)

aplicarCoercoesParams :: String -> [Expr] -> [Tipo] -> [Tipo] -> Result [Expr]
aplicarCoercoesParams _ [] [] [] = return []
aplicarCoercoesParams ctx (e : es) (tR : tRs) (tF : tFs) = do
  restExprs <- aplicarCoercoesParams ctx es tRs tFs
  case (tF, tR) of
    (TDouble, TInt) -> return (IntDouble e : restExprs)
    (TInt, TDouble) -> do
      warningMsg (ctx ++ " -> Passagem de parâmetro double para int causará perda de precisão.")
      return (DoubleInt e : restExprs)
    (t1, t2)
      | t1 == t2 -> return (e : restExprs)
      | otherwise -> do
          errorMsg (ctx ++ " -> Tipo de parâmetro incompatível na chamada da função.")
          return (e : restExprs)
aplicarCoercoesParams _ _ _ _ = return [] -- Fallback para segurança de tamanho de listas

-------------------------------------------------------------------------------
-- Expressões Relacionais e Lógicas
-------------------------------------------------------------------------------
checkExprR :: String -> ExprR -> TabelaFunc -> TabelaVar -> Result ExprR
checkExprR ctx exprRel envF envV = do
  let (e1, e2, construtor) = destruturarRel exprRel
  (e1', t1) <- checkExpr ctx e1 envF envV
  (e2', t2) <- checkExpr ctx e2 envF envV
  case (t1, t2) of
    (TString, TString) -> return (construtor e1' e2')
    (TString, _) -> do
      errorMsg (ctx ++ " -> O tipo string só pode ser comparado com outra string.")
      return (construtor e1' e2')
    (_, TString) -> do
      errorMsg (ctx ++ " -> O tipo string só pode ser comparado com outra string.")
      return (construtor e1' e2')
    (TInt, TInt) -> return (construtor e1' e2')
    (TDouble, TDouble) -> return (construtor e1' e2')
    (TInt, TDouble) -> return (construtor (IntDouble e1') e2')
    (TDouble, TInt) -> return (construtor e1' (IntDouble e2'))

destruturarRel :: ExprR -> (Expr, Expr, Expr -> Expr -> ExprR)
destruturarRel (Req a b) = (a, b, Req)
destruturarRel (Rdif a b) = (a, b, Rdif)
destruturarRel (Rlt a b) = (a, b, Rlt)
destruturarRel (Rgt a b) = (a, b, Rgt)
destruturarRel (Rle a b) = (a, b, Rle)
destruturarRel (Rge a b) = (a, b, Rge)

checkExprL :: String -> ExprL -> TabelaFunc -> TabelaVar -> Result ExprL
checkExprL ctx (Rel r) envF envV = do
  r' <- checkExprR ctx r envF envV
  return (Rel r')
checkExprL ctx (And e1 e2) envF envV = do
  e1' <- checkExprL ctx e1 envF envV
  e2' <- checkExprL ctx e2 envF envV
  return (And e1' e2')

checkExprL ctx (Or e1 e2) envF envV = do
  e1' <- checkExprL ctx e1 envF envV
  e2' <- checkExprL ctx e2 envF envV
  return (Or e1' e2')

checkExprL ctx (Not e) envF envV = do
  e' <- checkExprL ctx e envF envV
  return (Not e')

-------------------------------------------------------------------------------
-- Comandos e Blocos
-------------------------------------------------------------------------------
checkComando :: String -> Comando -> TabelaFunc -> TabelaVar -> Tipo -> Result Comando
checkComando ctx (If expL b1 b2) envF envV tRetFunc = do
  expL' <- checkExprL ctx expL envF envV
  b1' <- checkBloco ctx b1 envF envV tRetFunc
  b2' <- checkBloco ctx b2 envF envV tRetFunc
  return (If expL' b1' b2')

checkComando ctx (While expL b) envF envV tRetFunc = do
  expL' <- checkExprL ctx expL envF envV
  b' <- checkBloco ctx b envF envV tRetFunc
  return (While expL' b')

checkComando ctx (Atrib varId expr) envF envV _ = do
  let ctxLocal = ctx ++ " na atribuição de '" ++ varId ++ "'"
  case M.lookup varId envV of
    Nothing -> do
      errorMsg (ctxLocal ++ " -> Tentativa de atribuir a uma variável não declarada.")
      return (Atrib varId expr)
    Just tVar -> do
      (expr', tExpr) <- checkExpr ctxLocal expr envF envV
      case (tVar, tExpr) of
        (TDouble, TInt) -> return (Atrib varId (IntDouble expr'))
        (TInt, TDouble) -> do
          warningMsg (ctxLocal ++ " -> Atribuição de valor double para variável int perderá precisão.")
          return (Atrib varId (DoubleInt expr'))
        (t1, t2)
          | t1 == t2 -> return (Atrib varId expr')
          | otherwise -> do
              errorMsg (ctxLocal ++ " -> Tipos incompatíveis na atribuição.")
              return (Atrib varId expr')

checkComando ctx (Ret (Just expr)) envF envV tRetFunc = do
  let ctxLocal = ctx ++ " no comando return"
  (expr', tExpr) <- checkExpr ctxLocal expr envF envV
  case (tRetFunc, tExpr) of
    (TDouble, TInt) -> return (Ret (Just (IntDouble expr')))
    (TInt, TDouble) -> do
      warningMsg (ctxLocal ++ " -> Retornar um double em uma função int causará perda de precisão.")
      return (Ret (Just (DoubleInt expr')))
    (tF, tE)
      | tF == tE -> return (Ret (Just expr'))
      | otherwise -> do
          errorMsg (ctxLocal ++ " -> Tipo do valor retornado é incompatível com a assinatura da função.")
          return (Ret (Just expr'))

checkComando ctx (Ret Nothing) _ _ tRetFunc =
  if tRetFunc == TVoid
    then return (Ret Nothing)
    else do
      errorMsg (ctx ++ " no comando return -> Retorno vazio não é permitido em funções que esperam valor.")
      return (Ret Nothing)

checkComando ctx (Imp expr) envF envV _ = do
  (expr', _) <- checkExpr (ctx ++ " no print") expr envF envV
  return (Imp expr')

checkComando ctx (Leitura varId) _ envV _ =
  if M.member varId envV
    then return (Leitura varId)
    else do
      errorMsg (ctx ++ " no read -> Tentativa de ler para uma variável não declarada: " ++ varId)
      return (Leitura varId)

checkComando ctx (Proc idProc args) envF envV _ = do
  let ctxLocal = ctx ++ " na chamada do procedimento '" ++ idProc ++ "'"
  (exprChamada, _) <- checkExpr ctxLocal (Chamada idProc args) envF envV
  case exprChamada of
    Chamada idF argsFinais -> return (Proc idF argsFinais)
    _ -> return (Proc idProc args)

checkBloco :: String -> Bloco -> TabelaFunc -> TabelaVar -> Tipo -> Result Bloco
checkBloco ctx bloco envF envV tRetFunc = mapM (\c -> checkComando ctx c envF envV tRetFunc) bloco

-------------------------------------------------------------------------------
-- Checagem do Escopo de Funções
-------------------------------------------------------------------------------
checkTodasFuncoes :: [(Id, [Var], Bloco)] -> TabelaFunc -> TabelaVar -> Result [(Id, [Var], Bloco)]
checkTodasFuncoes [] _ _ = return []
checkTodasFuncoes ((idF, params, bloco) : xs) envF envG = do
  let ctxFunc = "na função '" ++ idF ++ "'"
      tRet = case M.lookup idF envF of Just (_, t) -> t; Nothing -> TVoid

  envLocal <- buildVarEnv ctxFunc params M.empty
  blocoDecorado <- checkBloco ctxFunc bloco envF envLocal tRet
  restoFuncoes <- checkTodasFuncoes xs envF envG
  return ((idF, params, blocoDecorado) : restoFuncoes)