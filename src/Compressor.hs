{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Compressor.hs
--}

module Compressor (kmeans, changedCluster,
    assignToNewClusters, runIteration, hasConverged) where

import System.Random (StdGen, randomR)
import Lib (Clusters, ArgStruct(..), Cluster(..), Pixels, Pixel(..), Color(..))
import Data.List (minimumBy)

kmeans :: Color -> Color -> Double
kmeans c1 c2 = sqrt (fromIntegral (
    ((r c1) - (r c2)) ^ (2 :: Int) + 
    ((g c1) - (g c2)) ^ (2 :: Int) + 
    ((b c1) - (b c2)) ^ (2 :: Int)))

fClosestCluster :: Clusters -> Color -> Maybe Cluster
fClosestCluster [] _ = Nothing
fClosestCluster clusters color =
    Just $ minimumBy (\c1 c2 -> compare (kmeans (cColor c1) color)
                                        (kmeans (cColor c2) color)) clusters

adjoutPixelToCluster :: Cluster -> Pixel -> Cluster
adjoutPixelToCluster (Cluster color pixels)
    pixel = Cluster color (pixel : pixels)

assToClusters :: Clusters -> Pixels -> Clusters
assToClusters clusters pixels =
    let emptyClusters = initializeClusters clusters
    in foldl assignPixelToCluster emptyClusters pixels

initializeClusters :: Clusters -> Clusters
initializeClusters clusters = map (\c -> Cluster (cColor c) []) clusters

assignPixelToCluster :: Clusters -> Pixel -> Clusters
assignPixelToCluster currentClusters pixel =
    case fClosestCluster currentClusters (pColor pixel) of
        Nothing -> currentClusters
        Just closestCluster ->
            map (\c -> if cColor c == cColor closestCluster
                       then adjoutPixelToCluster c pixel
                       else c) currentClusters

computeAverageColor :: [Pixel] -> Color
computeAverageColor [] = Color 0 0 0
computeAverageColor pxs =
    let (rs, gs, bs) = unzip3 [(r c, g c, b c) | Pixel c _ <- pxs]
        len = fromIntegral (length pxs) :: Float
    in Color (round ((fromIntegral (sum rs)) / len))
             (round ((fromIntegral (sum gs)) / len))
             (round ((fromIntegral (sum bs)) / len))

changedCluster :: Clusters -> Clusters
changedCluster = map updateCluster
  where
    updateCluster :: Cluster -> Cluster
    updateCluster (Cluster _ []) = Cluster (Color 0 0 0) []
    updateCluster (Cluster _ pixels) =
        let avgColor = computeAverageColor pixels
        in Cluster avgColor pixels

assignToNewClusters :: Clusters -> Pixels -> Clusters
assignToNewClusters oldClusters _ =
    let allPixels = concatMap cPixels oldClusters
        newClusterColors = map (\c -> cColor c) (changedCluster oldClusters)
        emptyNewClusters = map (\c -> Cluster c []) newClusterColors
    in assToClusters emptyNewClusters allPixels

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
    maxDistance = maximum $ zipWith kmeans
                             (map cColor oldClusters)
                             (map cColor newClusters)