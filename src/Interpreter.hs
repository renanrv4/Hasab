Module Interpreter where

import AST
import InterpreterUtils
import Control.Monad (foldM, zipWithM)
import Data.Map (Map)   
import qualified Data.Map as Map

type Env = Map String Value -- Map global de variáveis e declaração de funções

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

    UnaryOp op e -> do
        v <- evalExpr env e
        case op of
            Not -> case v of
                (VBool b) -> Right (VBool (not b))
                _ Left -> "Não é booleano para a negação !"
            Neg -> case v of
                (VInt x) -> Right (VInt (-x))
                (VFloat x) -> Right (VFloat (-x))
                _ Left -> "O tipo não é inteiro nem float" 

    IfThenElse b e1 e2 -> do
        condition <- evalExpr env b
        case condition of
            VBool True -> evalExpr env e1
            VBool False -> evalExpr env e2
            _ -> Left "A condição do if não é booleana"
    
    Index name indexes -> do -- Index (Index (x, i)) j = x[i][j]
        list <- evalExpr env name
        idx <- evalExpr env indexes
        case (list, idx) of
            (VList xs, VInt i)
                | i < 1 || i > lenght xs -> -- em matlab é indexado em 1, então dá pra seguir com isso
                    Left "Índice fora dos limites"
                | otherwise -> Right (xs !! (i -1))
            (VList xs, _)
                Left "O índice tem que ser inteiro"
            _ -> Left "Não é um acesso válido de uma lista"

    -- Let fazer depois

    -- Call fazer depois

    

