module Main where

import Plotter

main :: IO ()
main = do
    result <- plot
        [1, 2, 3, 4, 5]
        [1, 4, 9, 16, 25]

    case result of
        Left err -> putStrLn ("Erro: " ++ err)
        Right () -> putStrLn "Arquivo plot_data.dat gerado com sucesso!"