{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Cluster.hs
--}

module Cluster (createCluster,
    assignToClusters,
    findClosestCluster,
    addPixelToCluster) where

import Lib (Clusters, Cluster(..), Color(..), Pixels, Pixel(..))
import System.Random (StdGen, randomR)
import Compressor (kmeans)
import Data.List (minimumBy)

generateColor :: StdGen -> (Color, StdGen)
generateColor seed =
    let (r1, seed1) = randomR (0 :: Int, 255 :: Int) seed
        (g1, seed2) = randomR (0 :: Int, 255 :: Int) seed1
        (b1, seed3) = randomR (0 :: Int, 255 :: Int) seed2
    in (Color r1 g1 b1, seed3)


-- | Create a cluster of colors
-- | Int is the number of clusters to create
-- | StdGen is the seed for the random generator
-- | Return a list of clusters
createCluster :: Int -> StdGen -> Clusters
createCluster 0 _ = []
createCluster nb seed =
    let (newColor, newSeed) = generateColor seed
    in Cluster newColor [] : createCluster (nb - 1) newSeed

assignToClusters :: Clusters -> Pixels -> Clusters
assignToClusters clusters pixels = foldl assignPixelToCluster clusters pixels
  where
    assignPixelToCluster :: Clusters -> Pixel -> Clusters
    assignPixelToCluster currentClusters pixel =
        let closestCluster = findClosestCluster currentClusters (pColor pixel)
        in map (\c -> if Just c == closestCluster then 
            addPixelToCluster c pixel else c) currentClusters

findClosestCluster :: Clusters -> Color -> Maybe Cluster
findClosestCluster [] _ = Nothing
findClosestCluster clusters color =
    Just $ minimumBy (\c1 c2 -> compare (kmeans (cColor c1) color) 
        (kmeans (cColor c2) color)) clusters

addPixelToCluster :: Cluster -> Pixel -> Cluster
addPixelToCluster (Cluster color pixels) pixel = Cluster color (pixel : pixels)
