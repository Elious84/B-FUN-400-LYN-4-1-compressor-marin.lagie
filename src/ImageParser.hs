{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- ImageParser
-}

module ImageParser (parseImage, parsePixelsFromContent) where

import Lib (ArgStruct(..), Cluster(..), Color(..), Pixel(..), Clusters)
import System.Random (StdGen)
import Data.Char (isDigit)
import Compressor (assignToNewClusters)
import Error (ExceptionType(..))
import Data.List (isPrefixOf, isInfixOf)
import Text.Read (readMaybe)
import Data.List (minimumBy)

parseColor :: String -> Maybe Color
parseColor s =
    let trimmed = filter (\c -> c /= '(' && c /= ')') s
        parts = words $ map (\c -> if c == ',' then ' ' else c) trimmed
    in if length parts >= 3
       then case (readMaybe (parts !! 0) :: Maybe Int,
                  readMaybe (parts !! 1) :: Maybe Int,
                  readMaybe (parts !! 2) :: Maybe Int) of
            (Just r', Just g', Just b') -> Just (Color r' g' b')
            _ -> Nothing
       else Nothing


parsePosition :: String -> Maybe (Int, Int)
parsePosition s =
    let trimmed = filter (\c -> c /= '(' && c /= ')') s
        parts = words $ map (\c -> if c == ',' then ' ' else c) trimmed
    in if length parts >= 2
       then case (readMaybe (parts !! 0) :: Maybe Int, 
                  readMaybe (parts !! 1) :: Maybe Int) of
            (Just x, Just y) -> Just (x, y)
            _ -> Nothing
       else Nothing

parsePixel :: String -> Maybe Pixel
parsePixel line =
    let parts = words line
    in if length parts >= 2
        then Pixel <$> parseColor (parts !! 1) <*> parsePosition (parts !! 0)
        else Nothing


parsePixelsFromContent :: String -> [Pixel]
parsePixelsFromContent content =
    let ls = lines content
        pixelLines = filter (\l -> not
            ("--" `isPrefixOf` l) && not ("-" `isPrefixOf` l)) ls
    in foldr (\l acc -> case parsePixel l of
                           Just pixel -> pixel : acc
                           Nothing -> acc) [] pixelLines

parseImage :: ArgStruct -> Clusters -> StdGen -> Either ExceptionType Clusters
parseImage args initialClusters _ = do
    content <- maybe (Left $ FileError "Error") Right (file args)
    let pixels = parsePixelsFromContent content
    Right $ assignPixelsToClusters pixels initialClusters

assignPixelsToClusters :: [Pixel] -> Clusters -> Clusters
assignPixelsToClusters pixels clusters =
    foldr assignPixel clusters pixels

assignPixel :: Pixel -> Clusters -> Clusters
assignPixel p clusters =
    case findClosestCluster clusters (pColor p) of
        Nothing -> clusters
        Just closest -> map (updateCluster closest p) clusters

findClosestCluster :: Clusters -> Color -> Maybe Cluster
findClosestCluster [] _ = Nothing
findClosestCluster clusters color =
    Just $ minimumBy (compareDistance color) clusters
  where
    compareDistance col c1 c2 = compare
        (colorDistance (cColor c1) col) (colorDistance (cColor c2) col)

colorDistance :: Color -> Color -> Double
colorDistance c1 c2 = sqrt . fromIntegral $
    ((r c1 - r c2) ^ 2) + ((g c1 - g c2) ^ 2) + ((b c1 - b c2) ^ 2)

updateCluster :: Cluster -> Pixel -> Cluster -> Cluster
updateCluster closest p c
    | c == closest = Cluster (cColor c) (p : cPixels c)
    | otherwise = c
