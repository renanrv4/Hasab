module Main where

import System.Environment (getArgs)
import System.Exit (die)
import Parser
import Interpreter
import Control.Monad.Except (runExceptT)
import Text.Megaparsec (parse, errorBundlePretty)

main :: IO ()
main = do
    args <- getArgs

    case args of
        [filePath] -> do
            content <- readFile filePath

            case parse pProgram filePath content of
                Left err -> die (errorBundlePretty err)

                Right program -> do
                    result <- runExceptT (runProgram program)

                    case result of
                        Left err -> die err
                        Right env ->
                            putStrLn "Programa executado com sucesso!"

        _ -> die "Uso: Hasab <arquivo.hsb>"