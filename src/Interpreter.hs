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

-- Avaliação de Expressões
evalExpr :: Env -> Expr -> Either String Value
evalExpr env expr = case expr of

    -- Literais e Lista vazia
    LitInt num -> Right (VInt num)
    LitFloat num -> Right (VFloat num)
    LitBool b -> Right (VBool b)
    LitString s -> Right (VString s)
    
    Var name -> case Map.lookup name of
        Just value = Right value
        Nothing -> Left $ "Os dois velores velores"
    
    

