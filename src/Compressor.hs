{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Compressor.hs
--}

module Compressor (changedCluster,
    assignToNewClusters, runIteration, hasConverged) where

import ImageParser (distance)
import Lib (Clusters, Cluster(..), Pixels, Pixel(..), Color(..))
import Data.List (minimumBy)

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

changedCluster :: Clusters -> Clusters
changedCluster = map updateCluster
  where
    updateCluster (Cluster (Color 0 0 0) _) = Cluster (Color 0 0 0) []
    updateCluster (Cluster _ []) = Cluster (Color 0 0 0) []
    updateCluster (Cluster _ pixels) =
        let avgColor = computeAverageColor pixels
        in Cluster avgColor pixels

assignToNewClusters :: Clusters -> Pixels -> Clusters
assignToNewClusters oldClusters pixels =
    let newClusterColors = map cColor (changedCluster oldClusters)
        emptyNewClusters = map (\c -> Cluster c []) newClusterColors
    in foldl assignPixelToCluster emptyNewClusters pixels

runIteration :: Clusters -> Clusters
runIteration clusters =
    let allPixels = concatMap cPixels clusters
    in assignToNewClusters clusters allPixels

hasConverged :: Clusters -> Clusters -> Double -> Bool
hasConverged oldClusters newClusters limit =
    if length oldClusters /= length newClusters
    then False
    else maxDistance <= limit
  where
    maxDistance = maximum $ zipWith distance
                             (map cColor oldClusters)
                             (map cColor newClusters)
