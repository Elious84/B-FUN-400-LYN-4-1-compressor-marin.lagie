{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Main
-}


import System.Random (newStdGen, StdGen)
import Cluster (createCluster, displayCluster)
import ImageParser (parseImage)
import System.Environment (getArgs)
import ArgsParser (parseArgs, checkArgs, defaultArgStruct)
import Error (handleError)
import Lib (ArgStruct(..), Clusters)
import Compressor (runIteration, hasConverged)

main :: IO ()
main = do
    args <- getArgs
    seed <- newStdGen
    argStruct <- parseArgs defaultArgStruct args
    handleParsedArgs argStruct seed

handleParsedArgs :: ArgStruct -> StdGen -> IO ()
handleParsedArgs argStruct seed =
    case checkArgs argStruct of
        Left err -> handleError err
        Right validArgs ->
            case nb validArgs of
                Just n -> handleClusterCreation n seed validArgs
                Nothing -> putStrLn "Error: Invalid number"

handleClusterCreation :: Int -> StdGen -> ArgStruct -> IO ()
handleClusterCreation n seed argStruct =
    case parseImage argStruct (createCluster n seed) seed of
        Left err -> handleError err
        Right initialClusters ->
            case limit argStruct of
                Just l -> do
                    finalClusters <- iterateToConvergence initialClusters l
                    displayCluster finalClusters
                Nothing -> displayCluster initialClusters

iterateToConvergence :: Clusters -> Double -> IO Clusters
iterateToConvergence clusters convergenceLimit =
    let newClusters = runIteration clusters
    in if hasConverged clusters newClusters convergenceLimit
        then return newClusters
        else iterateToConvergence newClusters convergenceLimit