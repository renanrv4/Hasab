module Main where

import Parser
import TypeChecker
import Text.Megaparsec (parse, errorBundlePretty)
import System.IO (hPutStrLn, stderr)
import System.Exit (exitFailure)
import Text.Pretty.Simple (pPrint)

main :: IO ()
main = do
    input <- getContents

    case parse pProgram "<stdin>" input of
        Left err -> do
            hPutStrLn stderr "PARSER ERROR"
            hPutStrLn stderr (errorBundlePretty err)
            exitFailure

        Right ast ->
            case typeCheckProgramDefault ast of
                Left err -> do
                    hPutStrLn stderr "TYPE CHECKER ERROR"
                    hPutStrLn stderr err
                    exitFailure

                Right env -> do
                    putStrLn "TYPE CHECKER SUCCESS"
                    putStrLn "Type Environment:"
                    pPrint env
