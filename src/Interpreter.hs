module Interpreter where

import AST
import TypeChecker
import InterpreterUtils
import Control.Monad (foldM, zipWithM)
import Control.Monad.Except (throwError, liftEither)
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
    , ("matMul", VBuiltin MatMul)
    , ("plot", VBuiltin Plot)
    , ("scatter", VBuiltin Scatter)
    , ("bar", VBuiltin Bar)
    , ("plotFunctions", VBuiltin PlotFunctions)
    , ("print", VBuiltin Print)
    ]

-- Avaliação de Expressões
evalExpr :: Env -> Expr -> Eval Value
evalExpr env expr = case expr of

    -- Literais e Lista vazia
    LitInt num -> pure (VInt num)
    LitFloat num -> pure (VFloat num)
    LitBool b -> pure (VBool b)
    LitString s -> pure (VString s)
    EmptyList -> pure (VList [])

    Var name -> case Map.lookup name env of
        Just value -> pure value
        Nothing -> throwError "Variável não definida ainda"

    ListExpr exprs -> do
        values <- mapM (evalExpr env) exprs
        pure (VList values)

    BinaryOp op e1 e2 -> do
        v1 <- evalExpr env e1
        v2 <- evalExpr env e2
        if isArithmetic op
            then liftEither (evalArithmeticOps op v1 v2)
        else if isConjunction op
            then liftEither (evalListOps op v1 v2)
        else if isComparison op
            then liftEither (evalCompOps op v1 v2)
        else if isLogical op
            then liftEither (evalLogicalOps op v1 v2)
        else throwError "Não é um operador binário válido"

    UnaryOp op e -> do
        v <- evalExpr env e
        case op of
            Not -> case v of
                VBool b -> pure (VBool (not b))
                _ -> throwError "Não é booleano para a negação !"
            Neg -> case v of
                VInt x -> pure (VInt (-x))
                VFloat x -> pure (VFloat (-x))
                _ -> throwError "O tipo não é inteiro nem float"

    IfThenElse b e1 e2 -> do
        condition <- evalExpr env b
        case condition of
            VBool True -> evalExpr env e1
            VBool False -> evalExpr env e2
            _ -> throwError "A condição do if não é booleana"

    Index name indexes -> do
        list <- evalExpr env name
        idx <- evalExpr env indexes
        case (list, idx) of
            (VList xs, VInt i)
                | i < 1 || i > fromIntegral (length xs) -> throwError "Índice fora dos limites"
                | otherwise -> pure (xs !! (fromInteger i - 1))
            (VList _, _) -> throwError "O índice tem que ser inteiro"
            _ -> throwError "Não é um acesso válido de uma lista"

    Let decls body -> do
        localEnv <- foldM evalDeclaration env decls
        evalExpr localEnv body

    Call name args -> do
        func <- case Map.lookup name env of
            Just value -> pure value
            Nothing -> throwError ("A função " ++ name ++ " não foi definida ainda")

        argValues <- mapM (evalExpr env) args

        case func of
            VFunc params body closureEnv -> evalUserFunction name params body closureEnv argValues

            VBuiltin builtin -> evalBuiltin builtin argValues

            _ -> throwError (name ++ " não é uma função")

-- Avaliando declarações e alterando env
evalDeclaration :: Env -> Declaration -> Eval Env
evalDeclaration env decl = case decl of
    -- Anotação de função
    FuncAnnot name exprs -> pure env

    -- Definição de função
    FuncDef name params body ->
        let func = VFunc params body env
        in pure (Map.insert name func env) -- não tem como fazer por enquanto múltiplas definições de função

    -- Atribuição simples
    Assignment name Assign expr -> do
        vExpr <- evalExpr env expr
        pure (Map.insert name vExpr env)

    -- Atribuições compostas
    Assignment name op expr -> do
        vExpr <- evalExpr env expr
        prevValue <- case Map.lookup name env of
            Just value -> pure value
            Nothing -> throwError ("Variável " ++ name ++ " não encontrada")
        newValue <- case op of
            AddAssign -> liftEither (evalArithmeticOps Add prevValue vExpr)
            SubAssign -> liftEither (evalArithmeticOps Sub prevValue vExpr)
            MulAssign -> liftEither (evalArithmeticOps Mul prevValue vExpr)
            DivAssign -> liftEither (evalArithmeticOps Div prevValue vExpr)

        pure (Map.insert name newValue env)

    -- Atribuição em índices
    IndexAssignment target op expr -> do
        (name, indexExprs) <- case getIndexPath target of
            Just result -> pure result
            Nothing -> throwError "Índices inválidos"

        original <- case Map.lookup name env of
            Just value -> pure value
            Nothing -> throwError ("Matriz " ++ name ++ " não existe")

        indexes <- mapM (evalExpr env) indexExprs

        intIndexes <- mapM (\idx -> case idx of
                VInt i -> pure i
                _ -> throwError "O índice tem que ser inteiro"
            ) indexes

        vExpr <- evalExpr env expr

        newValue <- case op of
            Assign -> pure vExpr
            AddAssign -> do
                previous <- evalExpr env target
                liftEither (evalArithmeticOps Add previous vExpr)
            SubAssign -> do
                previous <- evalExpr env target
                liftEither (evalArithmeticOps Sub previous vExpr)
            MulAssign -> do
                previous <- evalExpr env target
                liftEither (evalArithmeticOps Mul previous vExpr)
            DivAssign -> do
                previous <- evalExpr env target
                liftEither (evalArithmeticOps Div previous vExpr)

        updated <- liftEither (updateAtIndices intIndexes original newValue)

        pure (Map.insert name updated env)

-- Avaliando funções builtin e funções criadas pelo usuário
evalUserFunction :: String -> [String] -> Expr -> Env -> [Value] -> Eval Value
evalUserFunction name params body closureEnv argValues 
    | length params /= length argValues = throwError "Quantidade de argumentos diferente"
    | otherwise = do
        let parameterEnv = Map.fromList (zip params argValues)
            -- Insere a função no ambiente local para permitir recursão.
            localEnv = Map.insert name (VFunc params body closureEnv) (Map.union parameterEnv closureEnv)
        
        evalExpr localEnv body

evalStatement :: Env -> Statement -> Eval Env
evalStatement env stmt = case stmt of
    ExprStatement expr -> do
        _ <- evalExpr env expr
        pure env  -- Uma expressão isolada não altera o env
    DeclarationStatement decl -> do
        newEnv <- evalDeclaration env decl
        pure newEnv

interpretProgram :: Env -> Program -> Eval Env
interpretProgram env program = foldM evalStatement env program

runProgram :: Program -> Eval Env
runProgram program = do
    _ <- liftEither (typeCheckProgramDefault program)
    interpretProgram initialEnv program