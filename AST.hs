module AST where

type Id = String


data Tipo = TDouble 
          | TInt 
          | TString 
          | TVoid deriving (Show, Eq)

data TCons = CDouble Double 
           | CInt Int 
           deriving Show

data Expr = Add Expr Expr 
          | Sub Expr Expr 
          | Mul Expr Expr 
          | Div Expr Expr 
          | Neg Expr
          | Const TCons 
          | IdVar String -- por exemplo x + 2  seria Add (IdVar "x") (Const (CInt 2))
          | Chamada Id [Expr] 
          | Lit String
          | IntDouble Expr -- double y = 5; transforma pra double: IntDouble (Const (CInt 5))
          | DoubleInt Expr deriving Show

data ExprR = Req Expr Expr 
           | Rdif Expr Expr 
           | Rlt Expr Expr
           | Rgt Expr Expr 
           | Rle Expr Expr 
           | Rge Expr Expr deriving Show

data ExprL = And ExprL ExprL 
           | Or ExprL ExprL 
           | Not ExprL 
           | Rel ExprR deriving Show

-- A Var guarda o nome (Id), o tipo (Tipo) e um Int (que é o endereço de memória dela na JVM).
data Var = Id :#: (Tipo, Int) deriving Show

--A Funcao guarda o nome (Id), os parâmetros ([Var]) e o tipo de retorno (Tipo).
data Funcao = Id :->: ([Var], Tipo) deriving Show

data Programa = Prog [Funcao] [(Id, [Var], Bloco)] [Var] Bloco deriving Show

type Bloco = [Comando]

data Comando = If ExprL Bloco Bloco
             | While ExprL Bloco
             | Atrib Id Expr
             | Leitura Id
             | Imp Expr
             | Ret (Maybe Expr)
             | Proc Id [Expr] deriving Show -- (Pode ser impresso na tela) Show :: a(Tipo de dado qualquer) -> String


-- (Add (Const 1) (Mul (Const 2) (Const 3))) -> exemplo do 1 + 2 * 3
-- Add (Const (CInt 1)) (Add (Const (CInt 2)) (Const (CInt 3))) (que é 1 + (2 + 3))
                
                
