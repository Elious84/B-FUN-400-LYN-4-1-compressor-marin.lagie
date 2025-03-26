{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Compressor
-}

module Compressor (changedCluster,
    assignToNewClusters, runIteration, hasConverged) where

import ImageParser (distance)
import Lib (Clusters, Cluster(..), Pixels, Pixel(..), Color(..))
import Data.List (minimumBy)
import System.Random (randomRIO)
import Control.Monad.State

closestCluster :: Clusters -> Color -> Maybe Cluster
closestCluster [] _ = Nothing
closestCluster clusters color =
    Just $ minimumBy (\c1 c2 -> compare (distance (cColor c1) color)
                                        (distance (cColor c2) color)) clusters

addPixelToCluster :: Cluster -> Pixel -> Cluster
addPixelToCluster (Cluster color pixels) pixel =
    Cluster color (pixel : pixels)

assignPixelToCluster :: Clusters -> Pixel -> Clusters
assignPixelToCluster currentClusters pixel =
    case closestCluster (filter (\c -> cColor c /= Color 0 0 0)
        currentClusters) (pColor pixel) of
        Nothing -> currentClusters
        Just nearestCluster ->
            map (\c -> if cColor c == cColor nearestCluster
                       then addPixelToCluster c pixel
                       else c) currentClusters

computeAverageColor :: [Pixel] -> Color
computeAverageColor [] = Color 0 0 0
computeAverageColor pxs =
    let (rs, gs, bs) = unzip3 [(r c, g c, b c) | Pixel c _ <- pxs]
        len = fromIntegral (length pxs) :: Float
    in Color (round (fromIntegral (sum rs) / len))
             (round (fromIntegral (sum gs) / len))
             (round (fromIntegral (sum bs) / len))

changedCluster :: Clusters -> IO Clusters
changedCluster clusters = evalStateT
    (mapM (updateCluster clusters) clusters) []

updateCluster :: Clusters -> Cluster -> StateT [Color] IO Cluster
updateCluster allClusters (Cluster _ []) = do
    validClusters <- liftIO $ getValidClusters allClusters
    if null validClusters
        then return defaultCluster
        else selectNewCluster validClusters
updateCluster _ (Cluster _ pixels) =
    return $ Cluster (computeAverageColor pixels) pixels

getValidClusters :: Clusters -> IO Clusters
getValidClusters = return . filter hasEnoughPixels
  where hasEnoughPixels (Cluster _ pixels) = length pixels > 1

defaultCluster :: Cluster
defaultCluster = Cluster (Color 0 0 0) []

selectNewCluster :: Clusters -> StateT [Color] IO Cluster
selectNewCluster validClusters = do
    randomIndex <- liftIO $ randomRIO (0, length validClusters - 1)
    let Cluster _ pixels = validClusters !! randomIndex
    availablePixels <- getAvailablePixels pixels
    if null availablePixels
        then return defaultCluster
        else selectPixel availablePixels

getAvailablePixels :: [Pixel] -> StateT [Color] IO [Pixel]
getAvailablePixels pixels = do
    usedColors <- get
    return $ filter (\(Pixel color _) -> color `notElem` usedColors) pixels

selectPixel :: [Pixel] -> StateT [Color] IO Cluster
selectPixel availablePixels = do
    randomPixelIndex <- liftIO $ randomRIO (0, length availablePixels - 1)
    let Pixel chosenColor _ = availablePixels !! randomPixelIndex
    modify (chosenColor :)
    return $ Cluster chosenColor [Pixel chosenColor (0, 0)]

assignToNewClusters :: Clusters -> Pixels -> IO Clusters
assignToNewClusters oldClusters pixels = do
    newClusters <- changedCluster oldClusters
    let newClusterColors = map cColor newClusters
        emptyNewClusters = map (\c -> Cluster c []) newClusterColors
    return $ foldl assignPixelToCluster emptyNewClusters pixels

runIteration :: Clusters -> IO Clusters
runIteration clusters = assignToNewClusters
    clusters (concatMap cPixels clusters)

hasConverged :: Clusters -> Clusters -> Double -> Bool
hasConverged oldClusters newClusters limit =
    if length oldClusters /= length newClusters
    then False
    else maxDistance <= limit
  where
    maxDistance = maximum $ zipWith distance
                             (map cColor oldClusters)
                             (map cColor newClusters)
