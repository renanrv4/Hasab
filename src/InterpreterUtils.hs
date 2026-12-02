module InterpreterUtils where

import AST
import Control.Monad (foldM, zipWithM)
import Control.Monad.Except
import Control.Monad.IO.Class (liftIO)
import Data.Map (Map)   
import Data.List (transpose)
import qualified Data.Map as Map
import Plotter (plot, scatter, bar)

type Env = Map String Value -- Map global de variáveis e declaração de funções
type Eval a = ExceptT String IO a -- IO do programa

data Builtin
    = Sin
    | Cos
    | Tan
    | Sqrt
    | Log
    | Exp
    | Matrix
    | MatMul
    | Plot
    | Scatter
    | Bar
    | PlotFunctions
    | Print
    deriving (Show, Eq)

data Value 
    = VInt Integer
    | VFloat Double
    | VBool Bool
    | VString String
    | VList [Value]
    | VFunc [String] Expr Env
    | VBuiltin Builtin
    | VUnit

instance Show Value where
    show (VInt n) = "VInt " ++ show n
    show (VFloat n) = "VFloat " ++ show n
    show (VBool b) = "VBool " ++ show b
    show (VString s) = "VString " ++ show s
    show (VList xs) = "VList " ++ show xs
    show (VFunc params body _) =
        "VFunc " ++ show params ++ " " ++ show body
    show (VBuiltin builtin) = "<builtin: " ++ show builtin ++ ">"
    show VUnit = "VUnit"

-- Funções auxiliares de checagem
isArithmetic :: BinOp -> Bool
isArithmetic op = op `elem` [Add, Sub, Mul, Div, Pow, Mod]

isConjunction :: BinOp -> Bool
isConjunction op = op `elem` [Cons, Concat]

isComparison :: BinOp -> Bool
isComparison op = op `elem` [Eq, Neq, Lt, Gt, Leq, Geq]

isLogical :: BinOp -> Bool
isLogical op = op `elem` [And, Or]

-- Aplicação de operadores
applyArithmetic :: BinOp -> Double -> Double -> Either String Value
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
        (VInt x, VFloat y) -> compareValues op (fromIntegral x) y
        (VFloat x, VInt y) -> compareValues op x (fromIntegral y)
        (VFloat x, VFloat y) -> compareValues op x y
        (VBool x, VBool y) -> compareValues op x y
        (VString s1, VString s2) -> compareValues op s1 s2
        _ -> Left "Comparação inválida"

evalLogicalOps :: BinOp -> Value -> Value -> Either String Value
evalLogicalOps op e1 e2 =
    case (e1, e2) of
        (VBool b1, VBool b2) -> case (op) of
            And -> Right (VBool (b1 && b2))
            Or -> Right (VBool (b1 || b2))
            _ -> Left "Operador booleano inválido"
        _ -> Left "Tem que ser dois booleanos"

-- Funções Builtin e seus auxiliares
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

-- Função para recuperar o caminho numa matriz
getIndexPath :: Expr -> Maybe (String, [Expr])
getIndexPath expr =
    case expr of
        Var name -> Just (name, [])
        Index base idx -> do
            (name, indexes) <- getIndexPath base
            Just (name, indexes ++ [idx])
        _ -> Nothing

updateAtIndices :: [Integer] -> Value -> Value -> Either String Value
updateAtIndices indexes value newVal = case indexes of
    [] -> Left "Nenhum índice"
    (y:ys) ->
        case value of
            (VList xs)
                | y < 1 || y > fromIntegral (length xs) -> Left "Índice fora dos limites"
                | otherwise -> do
                    let pos = fromInteger (y-1)
                    if null ys
                        then
                            let updated = take pos xs ++ [newVal] ++ drop (pos + 1) xs -- pega os primeiros elementos até o índice, pega o índice depois pega os elementos de pos+1
                            in Right (VList updated) 
                        else do
                            updatedChild <- updateAtIndices ys (xs !! pos) newVal -- salva os resultados recursivamente até a lista vazia
                            let updated = take pos xs ++ [updatedChild] ++ drop (pos + 1) xs -- recupera o formato da matriz com os resultados
                            Right (VList updated) 

            _ -> Left "Não é possível fazer a atualização"

evalMatrix :: [Value] -> Either String Value
evalMatrix args = case args of
    [VInt rows, VInt cols]
        | rows <= 0 || cols <= 0 ->
            Left "matrix: dimensões devem ser positivas"

        | otherwise ->
            let row = VList (replicate (fromInteger cols) (VFloat 0.0))
                matrix = replicate (fromInteger rows) row
            in Right (VList matrix)

    _ -> Left "matrix: esperados dois argumentos inteiros"

-- Funções para auxiliar na multiplicação de matrizes
isRectangular :: [[Value]] -> Bool
isRectangular [] = False
isRectangular (row:rows) = all (\r -> length r == length row) rows -- checa se todas as linhas tem o mesmo tamanho

matrixDimensions :: [[Value]] -> Maybe (Int, Int)
matrixDimensions matrix
    | not (isRectangular matrix) = Nothing
    | otherwise = Just (length matrix, length (head matrix)) -- checa o n e m de uma matriz

canMultiply :: [[Value]] -> [[Value]] -> Bool
canMultiply a b = case (matrixDimensions a, matrixDimensions b) of
    (Just (_, colsA), Just (rowsB, _)) -> -- uma matriz (n x m), multiplica uma matriz (m x p) -> resulta em uma nova matriz (n x p)
        colsA == rowsB
    _ -> False

toRows :: [Value] -> Either String [[Value]] -- Tenta transformar VList rows em VList [VList[]]
toRows = mapM (\row -> case row of 
    VList xs -> Right xs
    _ -> Left "Todas as linhas precisam ser listas")

toDouble :: Value -> Either String Double
toDouble value = case value of
    VInt n -> Right (fromInteger n)
    VFloat n -> Right n
    _ -> Left "A matriz deve conter apenas valores numéricos"

toDoubleRow :: [Value] -> Either String [Double]
toDoubleRow = mapM toDouble

dotProduct :: [Double] -> [Double] -> Double
dotProduct xs ys = sum (zipWith (*) xs ys)

evalMatMul :: [Value] -> Either String Value
evalMatMul args = case args of
    [VList rowsA, VList rowsB] -> do
        matrixA <- toRows rowsA
        matrixB <- toRows rowsB
        if not (isRectangular matrixA && isRectangular matrixB)
            then Left "As matrizes não são retangulares"
        else if not (canMultiply matrixA matrixB)
            then Left "As matrizes não podem ser multiplicadas"
        else do
            matrixADouble <- mapM toDoubleRow matrixA
            matrixBDouble <- mapM toDoubleRow matrixB
            let transpostaB = transpose matrixBDouble
                result = map (\rowA -> map (dotProduct rowA) transpostaB) matrixADouble -- Pega a transposta de B e depois aplica o dotProduct de cada linha de A em cada coluna da transposta de B
            Right (VList (map (\row -> VList (map VFloat row)) result))
    _ -> Left "Precisam ser duas matrizes no R2"

-- Funções de prints
showValue :: Value -> String
showValue value =
    case value of
        VInt n -> show n
        VFloat n -> show n
        VBool b -> show b
        VString s -> s
        VList xs ->
            "[" ++ unwords (map showListValue xs) ++ "]"
        VFunc {} -> "<function>"
        VBuiltin {} -> "<builtin>"
        VUnit -> "()"

showListValue :: Value -> String
showListValue value =
    case value of
        VString s -> show s
        _ -> showValue value ++ "," 

evalGraph :: (String -> [Double] -> [Double] -> IO (Either String ())) -> [Value] -> Eval Value
evalGraph graphFunction args = case args of
    [VString name, VList xs, VList ys] -> do
        xs' <- liftEither (mapM toDouble xs)
        ys' <- liftEither (mapM toDouble ys)
        result <- liftIO (graphFunction name xs' ys')
        liftEither result
        pure VUnit

    _ -> throwError "esperado um nome e duas listas numéricas"

evalBuiltin :: Builtin -> [Value] -> Eval Value
evalBuiltin builtin args = case builtin of
    Sin -> liftEither (evalMathBuiltin Sin args)
    Cos -> liftEither (evalMathBuiltin Cos args)
    Tan -> liftEither (evalMathBuiltin Tan args)
    Sqrt -> liftEither (evalMathBuiltin Sqrt args)
    Log -> liftEither (evalMathBuiltin Log args)
    Exp -> liftEither (evalMathBuiltin Exp args)
    Matrix -> liftEither (evalMatrix args)
    MatMul -> liftEither (evalMatMul args)

    Plot -> evalGraph plot args
    Scatter -> evalGraph scatter args
    Bar -> evalGraph bar args

    PlotFunctions -> throwError "plotFunctions ainda não implementada"

    Print -> case args of
        [value] -> do
            liftIO (putStrLn (showValue value))
            pure VUnit
        _ -> throwError "print espera exatamente um argumento"