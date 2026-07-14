module Token where

data Token
  -- Id de variável
  = ID String
  -- constantes
  | NUMDOUBLE Double
  | NUMINT Int

  -- operacoes aritimeticas
  | ADD
  | SUB
  | MUL
  | DIV
  | LPAR --L de left no caso -> (
  | RPAR --R de right no caso -> )

  -- operadores logicos
  | AND -- &&
  | OR -- ||
  | NOT -- !

  -- operadores relacionais
  | REQ -- ==
  | RNE -- /=
  | RLE -- <=
  | RLT -- <
  | RGE -- >=
  | RGT -- >
  
  -- comandos
  | IF
  | ELSE
  | ATRIB
  | WHILE
  | ESCR --escrita, eh o print
  | LEIT --leitura, eh o read
  | RET --famoso return ou retorno
  | LBRACK --chave a esquerda -> {
  | RBRACK --chave a direita -> }

  -- declaracoes de tipos
  | DECINT
  | DECDOUBLE
  | DECVOID
  | DECSTRING -- string nome por exemplo
  | LIT String -- texto bruto

  
  | VIRGULA -- ','
  | FIMLINHA -- ';'
  
  deriving (Eq, Show)
  
