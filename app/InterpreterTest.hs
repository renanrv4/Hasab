
module Main where

import AST
import Parser
import TypeChecker
import Interpreter

import Text.Megaparsec (parse)
import Text.Megaparsec.Error (errorBundlePretty)
import System.Exit (exitFailure)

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
                            print env
