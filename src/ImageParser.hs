{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- ImageParser.hs
--}

module ImageParser (parseImage) where

import Text.Read (readMaybe)
import Error (ExceptionType(FileError))
import Lib (File, Pixel(..), Color(..), Clusters, Cluster(..), ArgStruct(..), Pixels)
import Cluster (assignToClusters, createCluster)
import System.Random (StdGen, split)

parseLine :: String -> Maybe Pixel
parseLine line = case words line of
    [pos, color] -> do
        (x, y) <- parsePosition pos
        (red, green, blue) <- parseColor color
        if all (\v -> v >= 0 && v <= 255) [red, green, blue]
            then Just (Pixel (Color red green blue) (x, y))
            else Nothing
    _ -> Nothing

parseColor :: String -> Maybe (Int, Int, Int)
parseColor color = case readMaybe color of
    Just (red, green, blue) -> Just (red, green, blue)
    Nothing -> Nothing

parsePosition :: String -> Maybe (Int, Int)
parsePosition s = case words (map (\c -> if c == ',' || c == '(' || c == ')' 
    then ' ' else c) s) of
    [x, y] -> (,) <$> readMaybe x <*> readMaybe y
    _ -> Nothing

parseImage :: ArgStruct -> Clusters -> StdGen -> Either ExceptionType Clusters
parseImage arg initialClusters seed =
    case file arg of
        Nothing -> Left (FileError "File not provided")
        Just content -> case parsePixels content of
            Nothing -> Left (FileError "Invalid file format")
            Just pixels -> processClusters pixels initialClusters seed arg

parsePixels :: File -> Maybe Pixels
parsePixels content = mapM parseLine (lines content)

processClusters :: Pixels -> Clusters -> StdGen -> ArgStruct -> Either ExceptionType Clusters
processClusters pixels initialClusters seed arg =
    let clusters = assignToClusters initialClusters pixels
    in if all (not . null . cPixels) clusters
        then Right clusters
        else retryWithNewClusters arg clusters seed

retryWithNewClusters :: ArgStruct -> Clusters -> StdGen -> Either ExceptionType Clusters
retryWithNewClusters arg clusters seed =
    let (newSeed, nextSeed) = split seed
        newClusters = createCluster (length clusters) newSeed
    in parseImage arg newClusters nextSeed
