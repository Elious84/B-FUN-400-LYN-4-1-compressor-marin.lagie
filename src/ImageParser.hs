{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- ImageParser.hs
--}

module ImageParser (parseImage) where

import Text.Read (readMaybe)
import Error (ExceptionType(FileError))
import Lib (File, Pixel(..), Color(..), Clusters)
import Cluster (assignToClusters)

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

parseImage :: File -> Clusters -> Either ExceptionType Clusters
parseImage "" _ = Left (FileError "must have a file")
parseImage content initialClusters =
    let linesOfFile = lines content
        parsedPixels = mapM parseLine linesOfFile
    in case parsedPixels of
        Nothing -> Left (FileError "Invalid file format")
        Just pixels -> Right (assignToClusters initialClusters pixels)
