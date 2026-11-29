Module Interpreter where

import AST
import Control.Monad (foldM, zipWithM)
import Data.Map (Map)   
import qualified Data.Map as Map

type Env = Map String Value -- Map global de variáveis e declaração de funções

data Value 
    = VInt Int
    | VFloat Float
    | VBool Bool
    | VString String
    | VList [Value]
    | VFunc [String] Expr Env
    | VUnit
    deriving (Show, Eq)

-- Funções auxiliares de checagem
isArithmetic :: BinOp -> Bool
isArithmetic op = op `elem` [Add, Sub, Mul, Div, Pow, Mod]

isConjunction :: BinOp -> Bool
isConjunction op = op `elem` [Cons, Concat]

isComparison :: BinOp -> Bool
isComparison op = op `elem` [Eq, Neq, Lt, Gt, Leq, Geq]

isLogical :: BinOp -> Bool
isLogical op = op `elem` [And, Or]

applyArithmetic :: BinOp -> Float -> Float -> Either String Value
applyArithmetic op x y =
    case op of
        Add -> Right (VFloat (x + y))
        Sub -> Right (VFloat (x - y))
        Mul -> Right (VFloat (x * y))
        Div -> if y == 0
            then Left "Divisão por zero"
            else Right (VFloat (x / y))
        Pow -> Right (VFloat (x ** y))
        Mod -> Left "Mod com float não funciona"

compareValues :: Ord a => BinOp -> a -> a -> Either String Value
compareValues op x y =
    case op of
        Eq  -> Right (VBool (x == y))
        Neq -> Right (VBool (x /= y))
        Lt  -> Right (VBool (x < y))
        Gt  -> Right (VBool (x > y))
        Leq  -> Right (VBool (x <= y))
        Geq  -> Right (VBool (x >= y))
        _   -> Left "Operador inválido"

-- Funções para checagem dos operadores binários
evalArithmeticOps :: BinOp -> Value -> Value -> Either String Value
evalArithmeticOps op a b =
    case (a, b) of
        (VInt x, VInt y) -> case op of
            Add -> Right (VInt (x+y))
            Sub -> Right (VInt (x-y))
            Mul -> Right (VInt (x*y))
            Div -> if y == 0
                then Left "Divisão por zero"
                else Right (VInt (x `div` y)) -- só tem divisão inteira no caso VInt VInt
            Pow -> if y < 0
                then Left "Expoente negativo para operação inteira"
                else Right (VInt (x ^ y))
            Mod -> if y == 0
                then Left "Módulo por zero"
                else Right (VInt (x `mod` y))
        (VFloat x, VInt y) -> applyArithmetic op x (fromIntegral y)
        (VInt x, VFloat y) -> applyArithmetic op (fromIntegral x) y
        (VFloat x, VFloat y) -> applyArithmetic op x y  
        _ -> Left "Tipos incompatíveis"

evalListOps :: BinOp -> Value -> Value -> Either String Value
evalListOps op l1 l2 =
    case op of
        Cons -> case (l1, l2) of
            (value, VList xs) -> Right (VList (value : xs))
            (_, _) -> Left "O lado direito deve ser uma lista"
        Concat -> case (l1, l2) of
            (VList xs, VList ys) -> Right (VList (xs ++ ys))
            (VString s1, VString s2) -> Right (VString (s1 ++ s2))
            _ -> Left "Concatenação precisa de duas listas ou duas strings"

evalCompOps :: BinOp -> Value -> Value -> Either String Value
evalCompOps op e1 e2 = 
    case (e1, e2) of
        (VInt x, VInt y) -> compareValues op x y
        (VFloat x, VFloat y) -> compareValues op x y
        (VBool x, VBool y) -> compareValues op x y
        (VString s1, VString s2) -> compareValues op s1 s2
        (VList xs, VList ys) -> compareValues op xs ys
        _ -> Left "Comparação inválida"

evalLogicalOps :: BinOp -> Value -> Value -> Either String Value
evalLogicalOps op e1 e2 =
    case (e1, e2) of
        (VBool b1, VBool b2) -> case (op) of
            And -> Right (VBool (b1 && b2))
            Or -> Right (VBool (b1 || b2))
            _ -> Left "Operador booleano inválido"
        _ -> Left "Tem que ser dois booleanos"

-- Avaliação de Expressões
evalExpr :: Env -> Expr -> Either String Value
evalExpr env expr = case expr of

    -- Literais e Lista vazia
    LitInt num -> Right (VInt num)
    LitFloat num -> Right (VFloat num)
    LitBool b -> Right (VBool b)
    LitString s -> Right (VString s)
    ListExpr [] -> Right (VList [])

    Var name -> case Map.lookup name env of
        Just value -> Right value
        Nothing -> Left $ "Variável não definida ainda"
    
    ListExpr exprs -> do
        values <- mapM (evalExpr env) exprs -- avalia todos os itens da lista
        Right (VList values)

    BinaryOp op e1 e2 -> do
        v1 <- evalExpr env e1
        v2 <- evalExpr env e2
        if isArithmetic op
            then evalArithmeticOps op v1 v2
        else if isConjunction op
            then evalListOps op v1 v2
        else if isComparison op
            then evalCompOps op v1 v2
        else if isLogical op
            then evalLogicalOps op v1 v2
        else Left "Não é um operador binário válido"

    IfThenElse b e1 e2 -> do
        condition <- evalExpr env b
        case condition of
            VBool True -> evalExpr env e1
            VBool False -> evalExpr env e2
            _ -> Left "A condição do if não é booleana"
    
    Index name indexes -> case Map.lookup name env of
        Just list -> do
            
        Nothing -> Left $ "A lista não existe"
    
    

