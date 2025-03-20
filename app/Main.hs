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
import ArgsParser(parseArgs, checkArgs, defaultArgStruct)
import Error (handleError)

main :: IO ()
main = do
    args <- getArgs
    seed <- newStdGen
    parsedArgs <- parseArgs defaultArgStruct args
    case checkArgs parsedArgs of
        Left err -> handleError err
        Right argStruct -> 
            case parseImage argStruct (createCluster 2 seed) seed of
                Left err -> handleError err
                Right clusters -> print clusters