
module Main where

import AST
import Parser
import TypeChecker
import Interpreter
import InterpreterUtils

import Text.Megaparsec (parse)
import Text.Megaparsec.Error (errorBundlePretty)
import System.Exit (exitFailure)
import qualified Data.Map.Strict as Map
import Data.List (intercalate)

prettyPrintEnv :: Env -> IO ()
prettyPrintEnv env = do
    putStrLn "\n========== INTERPRETER ENVIRONMENT ==========\n"

    mapM_ printEntry (Map.toList env)

    putStrLn "\n============================================="

printEntry :: (String, Value) -> IO ()
printEntry (name, value) =
    putStrLn $ name ++ " = " ++ prettyValue value

prettyValue :: Value -> String
prettyValue value =
    case value of
        VInt n      -> show n
        VFloat n    -> show n
        VBool b     -> show b
        VString s   -> show s
        VList xs    -> "[" ++ intercalate ", " (map prettyValue xs) ++ "]"
        VFunc params _ _ -> "<function>(" ++ intercalate ", " params ++ ")"
        VBuiltin builtin -> "<builtin: " ++ show builtin ++ ">"
        VUnit       -> "()"

main :: IO ()
main = do
    input <- getContents

    case parse pProgram "<stdin>" input of
        Left err -> do
            putStrLn "PARSER ERROR"
            putStrLn (errorBundlePretty err)
            exitFailure

        Right program ->
            case typeCheckProgramDefault program of
                Left err -> do
                    putStrLn "TYPE CHECKER ERROR"
                    putStrLn err
                    exitFailure

                Right _ ->
                    case interpretProgram initialEnv program of
                        Left err -> do
                            putStrLn "INTERPRETER ERROR"
                            putStrLn err
                            exitFailure

                        Right env -> do
                            putStrLn "INTERPRETER SUCCESS"
                            prettyPrintEnv env
