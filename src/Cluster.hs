{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Cluster.hs
--}

import Lib (Clusters, Cluster(..), Color(..))

createCluster :: Int -> Clusters
createCluster nb = replicate nb (Cluster (Color 0 0 0) [])