module Plotter (plot, scatter, bar) where

import System.Process (callProcess)
import System.IO
import System.Directory
import Control.Exception (bracket)

validatePlotData :: [Double] -> [Double] -> Either String ()
validatePlotData xs ys
    | null xs || null ys =
        Left "plot: as listas não podem ser vazias"
    | length xs /= length ys =
        Left "plot: as listas precisam ter o mesmo tamanho"
    | otherwise =
        Right ()

generateDataFile :: FilePath -> [Double] -> [Double] -> IO ()
generateDataFile path xs ys = do
    let points = zip xs ys

        content = unlines
            [ show x ++ " " ++ show y
            | (x, y) <- points
            ]

    writeFile path content

generatePlotScript :: FilePath -> FilePath -> IO ()
generatePlotScript scriptPath dataPath = do
    let content = unlines
            [ "set title 'Hasab Plot'"
            , "set xlabel 'X'"
            , "set ylabel 'Y'"
            , "set grid"
            , "plot '" ++ dataPath ++ "' using 1:2 with linespoints title 'Data'"
            , "pause -1 'Pressione Enter para fechar o grafico'"
            ]

    writeFile scriptPath content

generateScatterScript :: FilePath -> FilePath -> IO ()
generateScatterScript scriptPath dataPath = do
    let content = unlines
            [ "set title 'Hasab Plot'"
            , "set xlabel 'X'"
            , "set ylabel 'Y'"
            , "set grid"
            , "plot '" ++ dataPath ++ "' using 1:2 with points pointtype 7 pointsize 1.5 title 'Data'"
            , "pause -1 'Pressione Enter para fechar o grafico'"
            ]

    writeFile scriptPath content

generateBarsScript :: FilePath -> FilePath -> IO ()
generateBarsScript scriptPath dataPath = do
    let content = unlines
            [ "set title 'Hasab Plot'"
            , "set xlabel 'X'"
            , "set ylabel 'Y'"
            , "set grid"
            , "set style data histograms"
            , "set style fill solid"
            , "plot '" ++ dataPath ++ "' using 2:xtic(1) with boxes title 'Vendas'"
            , "pause -1 'Pressione Enter para fechar o grafico'"
            ]

    writeFile scriptPath content

plot :: String -> [Double] -> [Double] -> IO (Either String ())
plot name xs ys =
    case validatePlotData xs ys of
        Left err -> pure (Left err)
        Right () -> do
            let dataPath = "plots/plot_" ++ name ++ ".dat"
            let scriptPath = "plots/plot_" ++ name ++ ".gp"
            createDirectoryIfMissing True "plots"
            generateDataFile dataPath xs ys
            generatePlotScript scriptPath dataPath
            callProcess "gnuplot" [scriptPath]
            pure (Right ())

scatter :: String -> [Double] -> [Double] -> IO (Either String ())
scatter name xs ys =
    case validatePlotData xs ys of
        Left err -> pure (Left err)
        Right () -> do
            let dataPath = "plots/scatter_" ++ name ++ ".dat"
            let scriptPath = "plots/scatter_" ++ name ++ ".gp"
            createDirectoryIfMissing True "plots"
            generateDataFile dataPath xs ys
            generateScatterScript scriptPath dataPath
            callProcess "gnuplot" [scriptPath]
            pure (Right ())

bar :: String -> [Double] -> [Double] -> IO (Either String ())
bar name xs ys =
    case validatePlotData xs ys of
        Left err -> pure (Left err)
        Right () -> do
            let dataPath = "plots/bar_" ++ name ++ ".dat"
            let scriptPath = "plots/bar_" ++ name ++ ".gp"
            createDirectoryIfMissing True "plots"
            generateDataFile dataPath xs ys
            generateBarsScript scriptPath dataPath
            callProcess "gnuplot" [scriptPath]
            pure (Right ())

