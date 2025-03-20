{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Cluster.hs
--}

module Cluster (createCluster,
    createValidatedClusters,
    assignToClusters,
    findClosestCluster,
    addPixelToCluster) where

import Lib (Clusters, Cluster(..), Color(..), Pixels, Pixel(..))
import System.Random (StdGen, randomR)
import Compressor (kmeans)
import Data.List (minimumBy)

-- | Check if all clusters are not empty
-- | StdGen is the seed for the random generator
-- | Clusters is the list of clusters to check
-- | Int is the number of clusters to create
validateClusters :: StdGen -> Clusters -> Int -> Clusters
validateClusters seed clusters size
    | all (not . null . cPixels) clusters = clusters
    | otherwise = createValidatedClusters size seed

-- | Generate a random color
-- | StdGen is the seed for the random generator
-- | Return a tuple with a random color and the new seed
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


-- | Creates clusters that are checked, no cluster is empty
-- | Int is the number of clusters to create
-- | StdGen is the seed for the random generator
-- | Return a list of clusters
createValidatedClusters :: Int -> StdGen -> Clusters
createValidatedClusters nb seed = validateClusters seed (createCluster nb seed) nb

-- | Assign pixels to the closest cluster
-- | Clusters is the list of clusters
-- | Pixels is the list of pixels to assign
-- | Return a list of clusters
assignToClusters :: Clusters -> Pixels -> Clusters
assignToClusters clusters pixels = foldl assignPixelToCluster clusters pixels
  where
    assignPixelToCluster :: Clusters -> Pixel -> Clusters
    assignPixelToCluster currentClusters pixel =
        let closestCluster = findClosestCluster currentClusters (pColor pixel)
        in map (\c -> if Just c == closestCluster then 
            addPixelToCluster c pixel else c) currentClusters

-- | Find the closest cluster to a color
-- | Clusters is the list of clusters
-- | Color is the color to compare
-- | Return the closest cluster
findClosestCluster :: Clusters -> Color -> Maybe Cluster
findClosestCluster [] _ = Nothing
findClosestCluster clusters color =
    Just $ minimumBy (\c1 c2 -> compare (kmeans (cColor c1) color) 
        (kmeans (cColor c2) color)) clusters

-- | Add a pixel to a cluster
-- | Cluster is the cluster to add the pixel to
-- | Pixel is the pixel to add
-- | Return the cluster with the pixel added
addPixelToCluster :: Cluster -> Pixel -> Cluster
addPixelToCluster (Cluster color pixels) pixel = Cluster color (pixel : pixels)
