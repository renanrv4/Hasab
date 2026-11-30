module Interpreter where

import AST
import TypeChecker
import InterpreterUtils
import Control.Monad (foldM, zipWithM)
import Data.Map (Map)   
import qualified Data.Map as Map

initialEnv :: Env
initialEnv = Map.fromList
    [ ("sin", VBuiltin Sin)
    , ("cos", VBuiltin Cos)
    , ("tan", VBuiltin Tan)
    , ("sqrt", VBuiltin Sqrt)
    , ("log", VBuiltin Log)
    , ("exp", VBuiltin Exp)
    , ("matrix", VBuiltin Matrix)
    , ("plot", VBuiltin Plot)
    , ("scatter", VBuiltin Scatter)
    , ("bar", VBuiltin Bar)
    , ("plotFunctions", VBuiltin PlotFunctions)
    ]

-- Avaliação de Expressões
evalExpr :: Env -> Expr -> Either String Value
evalExpr env expr = case expr of

    -- Literais e Lista vazia
    LitInt num -> Right (VInt num)
    LitFloat num -> Right (VFloat num)
    LitBool b -> Right (VBool b)
    LitString s -> Right (VString s)
    EmptyList -> Right (VList [])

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
                _ -> Left "Não é booleano para a negação !"
            Neg -> case v of
                (VInt x) -> Right (VInt (-x))
                (VFloat x) -> Right (VFloat (-x))
                _ -> Left "O tipo não é inteiro nem float" 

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
                | i < 1 || i > fromIntegral (length xs) -> -- em matlab é indexado em 1, então dá pra seguir com isso
                    Left "Índice fora dos limites"
                | otherwise -> Right (xs !! (fromInteger i - 1))
            (VList xs, _) -> Left "O índice tem que ser inteiro"
            _ -> Left "Não é um acesso válido de uma lista"

    Let decls body -> do
        localEnv <- foldM evalDeclaration env decls 
        evalExpr localEnv body
    
    Call name args -> do
        func <- case Map.lookup name env of
            Just value -> Right value
            Nothing -> Left ("A função " ++ name ++ " não foi definida ainda")
    
        argValues <- mapM (evalExpr env) args
    
        case func of
            VFunc params body closureEnv -> evalUserFunction name params body closureEnv argValues
    
            VBuiltin builtin -> evalBuiltin builtin argValues
    
            _ -> Left (name ++ " não é uma função")

-- Avaliando declarações e alterando env
evalDeclaration :: Env -> Declaration -> Either String Env
evalDeclaration env decl = case decl of
    -- Anotação de função
    (FuncAnnot name exprs) -> Right env 
    -- A checagem das anotações é feita no type checker
    -- efetivamente um FuncAnnot não altera o nosos env

    FuncDef name params body ->
        let func = VFunc params body env
        in Right (Map.insert name func env)

    (Assignment name Assign expr) -> do
        vExpr <- evalExpr env expr
        Right (Map.insert name vExpr env)

    (Assignment name op expr) -> do
        vExpr <- evalExpr env expr
        prevValue <- case Map.lookup name env of
            Just value -> Right value
            Nothing -> Left ("Variável " ++ name ++ " não encontrada")
        newValue <- case op of
            AddAssign -> evalArithmeticOps Add prevValue vExpr 
            SubAssign -> evalArithmeticOps Sub prevValue vExpr
            MulAssign -> evalArithmeticOps Mul prevValue vExpr
            DivAssign -> evalArithmeticOps Div prevValue vExpr
        Right (Map.insert name newValue env)

-- Avaliando funções builtin e funções criadas pelo usuário
evalUserFunction :: String -> [String] -> Expr -> Env -> [Value] -> Either String Value
evalUserFunction name params body closureEnv argValues 
    | length params /= length argValues = Left "Quantidade de argumentos diferente"
    | otherwise = do
        let parameterEnv = Map.fromList (zip params argValues)
            -- Insere a função no ambiente local para permitir recursão.
            localEnv = Map.insert name (VFunc params body closureEnv) (Map.union parameterEnv closureEnv)
        
        evalExpr localEnv body

evalMathBuiltin :: Builtin -> [Value] -> Either String Value
evalMathBuiltin builtin args =
    case args of
        [VFloat x] -> do
            result <- case builtin of
                Sin  -> Right (sin x)
                Cos  -> Right (cos x)
                Tan  -> Right (tan x)
                Sqrt
                    | x < 0 -> Left "sqrt: não tem suporte a números complexos"
                    | otherwise -> Right (sqrt x)
                Log
                    | x <= 0 -> Left "log: x não pode ser negativo"
                    | otherwise -> Right (logBase 10 x)
                Exp -> Right (exp x)

                _ -> Left "Função matemática inválida"

            if isNaN result || isInfinite result
                then Left "Resultado matemático inválido"
                else Right (VFloat result)

        _ -> Left "As funções matemáticas esperam um argumento Float"

evalMatrix :: [Value] -> Either String Value
evalMatrix args =
    case args of
        [VInt rows, VInt cols]
            | rows <= 0 || cols <= 0 ->
                Left "matrix: dimensões devem ser positivas"

            | otherwise ->
                let row = VList (replicate (fromInteger cols) (VFloat 0.0))
                    matrix = replicate (fromInteger rows) row
                in Right (VList matrix)

        _ -> Left "matrix: esperados dois argumentos inteiros"

evalBuiltin :: Builtin -> [Value] -> Either String Value
evalBuiltin builtin args =
    case builtin of
        Sin  -> evalMathBuiltin Sin args
        Cos  -> evalMathBuiltin Cos args
        Tan  -> evalMathBuiltin Tan args
        Sqrt -> evalMathBuiltin Sqrt args
        Log  -> evalMathBuiltin Log args
        Exp  -> evalMathBuiltin Exp args

        Matrix       -> evalMatrix args
        Plot         -> Left "plot ainda não implementada"
        Scatter      -> Left "scatter ainda não implementada"
        Bar          -> Left "bar ainda não implementada"
        PlotFunctions -> Left "plotFunctions ainda não implementada"

evalStatement :: Env -> Statement -> Either String Env
evalStatement env stmt = case stmt of 
    (ExprStatement expr) -> do
        t <- evalExpr env expr
        Right env -- Uma expressão isolada não altera o env
    (DeclarationStatement decl) -> do
        newEnv <- evalDeclaration env decl
        Right newEnv

interpretProgram :: Env -> Program -> Either String Env
interpretProgram env program = foldM evalStatement env program

runProgram :: Program -> Either String Env
runProgram program = do
    _ <- typeCheckProgramDefault program
    interpretProgram initialEnv program