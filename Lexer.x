{
module Lexer where

import Token
}

%wrapper "basic"

-- Definições (macros) do Alex
$digit = [0-9]          -- digits
$character = [a-zA-Z]

-- Nossas @rules (expressões regulares)
@numDouble = ($digit+\.$digit*) | (\.$digit+)
@numInt = $digit+
@Id = ($character($character+ | $digit+ | _+)*) 
    | (_(($character | $digit | _)+)) 
@literal = \"([^\"\\]|\\.)*\"


tokens :-

--reconhece espacos em brancos
<0> $white+ ;


-- operacoes aritimeticas
<0> "+" {\s -> ADD}  
<0> "-" {\s -> SUB}  
<0> "*" {\s -> MUL}  
<0> "/" {\s -> DIV}  
<0> "(" {\s -> LPAR}  
<0> ")" {\s -> RPAR}  

-- operadores relacionais
<0> "==" {\s -> REQ}  
<0> "/=" {\s -> RNE}  
<0> "<=" {\s -> RLE}  
<0> "<" {\s -> RLT}  
<0> ">=" {\s -> RGE}  
<0> ">" {\s -> RGT} 

-- operadores logicos
<0> "&&" {\s -> AND}  
<0> "||" {\s -> OR}  
<0> "!" {\s -> NOT}  

-- declaracoes de tipos
<0> "int" {\s -> DECINT}  
<0> "double" {\s -> DECDOUBLE}  
<0> "string" {\s -> DECSTRING}  
<0> "void" {\s -> DECVOID}  

-- comandos
<0> "if" {\s -> IF}  
<0> "else" {\s -> ELSE}  
<0> "while" {\s -> WHILE}  
<0> "=" {\s -> ATRIB} 
<0> "print" {\s -> ESCR}  
<0> "read" {\s -> LEIT}  
<0> "return" {\s -> RET} 
<0> "{" {\s -> LBRACK}  
<0> "}" {\s -> RBRACK}

<0> "," {\s -> VIRGULA}  
<0> ";" {\s -> FIMLINHA}

-- const e identif de var
<0> @Id {\s -> ID s}  
<0> @numInt {\s -> NUMINT (read s)}  
<0> @numDouble {\s -> NUMDOUBLE (read (normalizeNum s))}
<0> @literal {\s -> LIT (read s)}


{
-- As acoes tem tipo :: String -> Token

testLex = do s <- getLine
             print (alexScanTokens s)


normalizeNum ('.':cs) = "0." ++ cs  -- Transforma ".5" em "0.5"
normalizeNum s | last s == '.' = s ++ "0"  -- Transforma "5." em "5.0"
normalizeNum s = s

}
