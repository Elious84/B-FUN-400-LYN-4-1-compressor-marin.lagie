{--
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Main.hs
--}

import System.Random (newStdGen)
import Cluster (createCluster)
import ImageParser (parseImage)
import System.Environment (getArgs)
import ArgsParser(parseArgs)

main :: IO ()
main = do
    args <- getArgs
    seed <- newStdGen
    parsedArgs <- parseArgs args
    case parsedArgs of
        Left err -> putStrLn $ "Error: " ++ show err
        Right argStruct -> 
            case parseImage argStruct (createCluster 2 seed) seed of
                Left err -> putStrLn $ "Error: " ++ show err
                Right clusters -> print clusters