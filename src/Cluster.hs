{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Cluster.hs
--}

module Cluster (createCluster) where

import Lib (Clusters, Cluster(..), Color(..))
import System.Random (StdGen, randomR)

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