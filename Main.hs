module Main where

import AST
import Lexer qualified as L
import Parser (calc)
import Semantic -- Importa o seu verificador semântico adaptado com Result
import Bytecode(gerar)
import System.Environment (getArgs)
import System.IO (getContents)

main :: IO ()
main = do
  args <- getArgs
  let arquivoSaida = if length args < 2 then "saida_compilador.txt" else args !! 1

  conteudo <-
    if null args
      -- Aceita entrada via pipe (ex: cat teste.j-- | runghc Main.hs)
      then getContents
      else readFile (head args)

  -- 1. Executa a Análise Léxica
  let tokens = L.alexScanTokens conteudo

  -- 2. Executa a Análise Sintática
  let ast = calc tokens

  -- 3. Executa a Análise Semântica (Utilizando a mônada Result)
  let Result (temErro, logsFormatados, astDecorada) = checkPrograma ast

  -- Exibe os logs gerados diretamente no terminal (se houver algum)
  if null logsFormatados
    then putStrLn "Nenhum erro ou aviso semântico foi detectado no terminal."
    else putStr logsFormatados

  -- O status de erro/sucesso agora vem diretamente da mônada (primeiro elemento da tupla)
  let msgStatus =
        if temErro
          then "=== PROCESSO FALHOU: O CODIGO NAO COMPILOU DEVIDO A ERROS SEMANTICOS ==="
          else "=== PROCESSO CONCLUIDO: COMPILACAO BEM-SUCEDIDA (AVISOS ACEITOS) ==="

  -- Exibe o veredito final puro no terminal
  putStrLn "\n-------------------------------------------------------------------------------"
  putStrLn msgStatus
  putStrLn "-------------------------------------------------------------------------------"

  -- 4. Constrói o conteúdo final agrupado que irá para o arquivo .txt
  let relatorioTokens = "=== 1. ANÁLISE LÉXICA ===\n" ++ show tokens ++ "\n\n"
  let relatorioSintatico = "=== 2. ANÁLISE SINTÁTICA (AST DECORADA) ===\n" ++ show astDecorada ++ "\n\n"

  -- As mensagens já vêm formatadas de dentro do Result, basta usá-las
  let textoLogs =
        if null logsFormatados
          then "Nenhum erro ou aviso semântico foi detectado.\n"
          else logsFormatados

  let relatorioSemantico =
        "=== 3. ANÁLISE SEMÂNTICA (LOGS) ===\n"
          ++ textoLogs
          ++ "-------------------------------------------------------------------------------\n"
          ++ msgStatus
          ++ "\n"

  let conteudoFinal = relatorioTokens ++ relatorioSintatico ++ relatorioSemantico

  writeFile arquivoSaida conteudoFinal
  putStrLn "\n=== PROCESSO CONCLUÍDO E RELATÓRIO GERADO COM SUCESSO ==="

  -- 5. Executa a Geração de Código de Máquina (Apenas se a semântica aprovar)
  if not temErro
    then do
      let bytecodeStr = gerar "MainClass" astDecorada
      writeFile "bytecode.txt" bytecodeStr
      putStrLn "=== BYTECODE GERADO COM SUCESSO: Salvo em 'bytecode.txt' ==="
    else do
      putStrLn "=== GERAÇÃO DE BYTECODE ABORTADA: Corrija os erros semânticos acima. ==="